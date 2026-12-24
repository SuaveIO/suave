namespace Suave

open System
open System.Collections.Generic
open System.Threading.Tasks

open Suave.Sockets
open Suave.Utils.Bytes
open System.IO.Pipelines
open System.Buffers

/// Parser-internal outcome of a marker scan. Qualified access keeps its
/// `Error` case from shadowing `Result.Error` after `open Suave`.
[<Struct; RequireQualifiedAccess>]
type internal ScanResult =
  NeedMore | Found of found:int64 | Error of Error

[<Struct>]
type SelectResult =
  FailWith of error:Error | Continue of int64

type SelectFunction = ReadOnlyMemory<byte> -> int -> SelectResult

module Aux =
  /// Splits the segment list in two lits of ArraySegment; the first one containing a total of index bytes
  let inline split (bufferSequence:ReadOnlySequence<byte>) (index:int64) (select:SelectFunction) : SelectResult =
    // Use iteration instead of recursion to avoid FS3511 warning when called from task { }
    let mutable currentSequence = bufferSequence
    let mutable acc = 0L
    let mutable result = Unchecked.defaultof<SelectResult>
    let mutable finished = false
    
    while not finished do
      if currentSequence.Length = 0L then
        result <- Continue acc
        finished <- true
      else
        let pair = currentSequence.First
        if acc + int64 pair.Length < index then
          let selectResult = select pair pair.Length
          match selectResult with
          | Continue _ -> 
            currentSequence <- currentSequence.Slice(pair.Length)
            acc <- acc + int64 pair.Length
          | FailWith s -> 
            result <- FailWith s
            finished <- true
        elif acc + int64 pair.Length >= index then
          // We have reached the index within this segment
          let bytesRead = index - acc
          assert(bytesRead <= int64 Int32.MaxValue)
          let selectResult = select pair (int bytesRead)
          match selectResult with
          | Continue _ -> 
            result <- Continue(acc + bytesRead)
            finished <- true
          | FailWith s -> 
            result <- FailWith s
            finished <- true
        else 
          failwith "Suave.Web.split: invalid case"
    
    result

/// Lookup table of well-known lowercase HTTP header names. Allows the header
/// parser to avoid allocating a fresh string for the header name when the bytes
/// match a known header (case-insensitively). Names are kept in lowercase ASCII
/// because `getFirstCaseInsensitive`/`@@` expects keys in lowercase.
module internal KnownHeaders =

  // Common request/response headers. Order does not matter; lookup is bucketed by length.
  let private all : string[] =
    [|
      // length 4
      "host"
      // length 5
      "range"
      // length 6
      "accept"; "cookie"; "expect"; "origin"; "pragma"; "server"
      // length 7
      "referer"; "upgrade"
      // length 8
      "if-match"
      // length 10
      "connection"; "user-agent"; "set-cookie"; "keep-alive"
      // length 12
      "content-md5"
      // length 13
      "accept-ranges"; "authorization"; "cache-control"; "content-type"; "if-none-match"; "last-modified"
      // length 14
      "content-length"; "accept-charset"; "x-csrf-token"
      // length 15
      "accept-encoding"; "accept-language"; "x-forwarded-for"; "x-forwarded-by"
      // length 16
      "content-language"; "content-location"; "x-requested-with"; "x-forwarded-host"
      // length 17
      "if-modified-since"; "transfer-encoding"; "x-forwarded-proto"
      // length 19
      "content-disposition"; "if-unmodified-since"; "proxy-authenticate"
      // length 20
      "proxy-authorization"
      // length 25
      "strict-transport-security"
      // length 17
      "sec-websocket-key"
      // length 21
      "sec-websocket-version"
      // length 22
      "sec-websocket-protocol"
      // length 24
      "sec-websocket-extensions"
    |]

  // Bucket entries by length (max 32 — anything larger falls through to allocation).
  let private buckets : string[][] =
    let max = 32
    let counts = Array.zeroCreate<int> (max + 1)
    for h in all do
      if h.Length <= max then counts.[h.Length] <- counts.[h.Length] + 1
    let result = Array.init (max + 1) (fun i -> Array.zeroCreate<string> counts.[i])
    let idx = Array.zeroCreate<int> (max + 1)
    for h in all do
      if h.Length <= max then
        result.[h.Length].[idx.[h.Length]] <- h
        idx.[h.Length] <- idx.[h.Length] + 1
    result

  /// Case-insensitive ASCII equality between a byte span and a lowercase ASCII string.
  let inline asciiEqualsLowercase (span: System.ReadOnlySpan<byte>) (lower: string) : bool =
    if span.Length <> lower.Length then false
    else
      let mutable i = 0
      let mutable ok = true
      while ok && i < lower.Length do
        let b = span.[i]
        let bLower = if b >= 65uy && b <= 90uy then b + 32uy else b
        if bLower <> byte lower.[i] then ok <- false
        i <- i + 1
      ok

  /// Try to match a header-name byte span against the known set.
  /// Returns the canonical lowercase interned string on hit, null on miss.
  let tryMatch (span: System.ReadOnlySpan<byte>) : string =
    if span.Length > buckets.Length - 1 then null
    else
      let bucket = buckets.[span.Length]
      let mutable i = 0
      let mutable result : string = null
      while isNull result && i < bucket.Length do
        if asciiEqualsLowercase span bucket.[i] then result <- bucket.[i]
        i <- i + 1
      result

/// Interned ASCII byte-string lookups for HTTP request-line tokens.
/// The request line ("GET /foo HTTP/1.1") only ever contains a small finite
/// set of method and version tokens; recognising them by byte comparison and
/// returning a pre-allocated `string` constant avoids a `UTF8.GetString`
/// allocation per request for the method and per request for the version.
module internal KnownMethods =

  // Methods are case-sensitive in HTTP/1.1 (RFC 7230 §3.1.1) — no folding needed.
  let private all : string[] =
    [| "GET"; "POST"; "PUT"; "DELETE"; "HEAD"; "OPTIONS"; "PATCH"; "CONNECT"; "TRACE" |]

  let private bytesEqual (span: System.ReadOnlySpan<byte>) (s: string) : bool =
    if span.Length <> s.Length then false
    else
      let mutable i = 0
      let mutable ok = true
      while ok && i < s.Length do
        if span.[i] <> byte s.[i] then ok <- false
        i <- i + 1
      ok

  /// Return the interned method string, or `null` for an unknown method.
  let tryMatch (span: System.ReadOnlySpan<byte>) : string =
    let mutable i = 0
    let mutable result : string = null
    while isNull result && i < all.Length do
      if bytesEqual span all.[i] then result <- all.[i]
      i <- i + 1
    result

module internal KnownVersions =

  let v11 = "HTTP/1.1"
  let v10 = "HTTP/1.0"
  let v20 = "HTTP/2.0"

  let private bytesEqual (span: System.ReadOnlySpan<byte>) (s: string) : bool =
    if span.Length <> s.Length then false
    else
      let mutable i = 0
      let mutable ok = true
      while ok && i < s.Length do
        if span.[i] <> byte s.[i] then ok <- false
        i <- i + 1
      ok

  /// Return the interned version string, or `null` if unrecognised.
  let tryMatch (span: System.ReadOnlySpan<byte>) : string =
    if bytesEqual span v11 then v11
    elif bytesEqual span v10 then v10
    elif bytesEqual span v20 then v20
    else null

/// Outcome of `HttpReader.tryReadRequestHead`.
[<Struct>]
type internal BufferedHead =
  /// The head is not complete yet; nothing was consumed. Read more input and retry.
  | HeadIncomplete
  /// Not for the buffered parser (oversized, not HTTP/1.x, canceled or ended
  /// input); nothing was consumed. Use the streaming parser.
  | HeadStreaming
  /// Request line and headers were parsed and consumed: (method, path, rawQuery, version).
  | HeadParsed of line : struct (string * string * string * string)
  /// The head was consumed but is malformed.
  | HeadFailed of error : Error

[<AllowNullLiteral>]
type HttpReader(transport : ITransport, pipe: Pipe, cancellationToken: Threading.CancellationToken) =

  let mutable running : bool = true
  let mutable dirty : bool = false
  let dirtyLock = new obj()
  // Rent from Suave's private BufferPool — see Suave.Globals.BufferPool for rationale.
  let readLineBuffer = Suave.Globals.BufferPool.rent 8192
  // Scratch buffer for ASCII-lowercasing unknown header names.
  let nameLowerBuffer = Suave.Globals.BufferPool.rent 256

  let mutable readerCancellationTokenSource : Threading.CancellationTokenSource = null

  // Byte budget for the marker-delimited reads (`readUntilPattern`, `readLine`,
  // `readHeaders`) and `skip`, set while a multipart body is parsed so that the
  // parser cannot read past the request's Content-Length. Unlimited otherwise.
  let mutable readLimited = false
  let mutable readRemaining = Int64.MaxValue
  // Total bytes received from the transport (see `bytesReceived`).
  let mutable totalReceived = 0L

  static let bodyOverrun =
    InputDataError (Some 400, "Bad Request: body longer than its Content-Length")

  /// Consume a byte count from the read budget.
  let consumeBudget (n : int64) =
    if readLimited then readRemaining <- readRemaining - n

  /// Limit the marker-delimited reads and `skip` to the next `n` bytes of input
  /// until `clearReadLimit` is called.
  member internal x.setReadLimit (n : int64) =
    readLimited <- true
    readRemaining <- n

  /// Bytes left in the budget set by `setReadLimit`.
  member internal x.readLimitRemaining = readRemaining

  member internal x.clearReadLimit () =
    readLimited <- false
    readRemaining <- Int64.MaxValue

  member this.cancelPendingReads() =
    // Cancel the token first to stop any pending operations
    if readerCancellationTokenSource <> null && not readerCancellationTokenSource.IsCancellationRequested then
      try readerCancellationTokenSource.Cancel() with _ -> ()
    pipe.Reader.CancelPendingRead()

  member this.stop () =
    try
      lock dirtyLock (fun () ->
        if dirty then
          running <- false
          dirty <- false)
    with ex ->  ()

  /// Start reading from the transport into the pipe's next write buffer. The result
  /// must be passed to `commitReceived`. Together they are `readMoreData`, split so
  /// that a long-lived caller can await both steps itself instead of suspending inside
  /// a fresh task for every read.
  member x.receive () : SocketOp<int> =
    transport.read (pipe.Writer.GetMemory())

  /// Bytes received from the transport so far; only differences are meaningful.
  /// Read by the deadline sweeper to measure a request body's arrival rate.
  member internal x.bytesReceived = System.Threading.Volatile.Read(&totalReceived)

  /// Make the bytes of a completed `receive` available to the pipe reader.
  member x.commitReceived (received : Result<int,Error>) : SocketOp<unit> =
    match received with
    | Ok bytesRead ->
      if bytesRead > 0 then
        System.Threading.Volatile.Write(&totalReceived, totalReceived + int64 bytesRead)
        pipe.Writer.Advance(bytesRead)
        // Try to also complete the flush synchronously. PipeWriter.FlushAsync returns
        // ValueTask<FlushResult>; in steady state on a localhost benchmark this is the
        // overwhelmingly common case, so bypass the F# task builder entirely when it does.
        let flush = pipe.Writer.FlushAsync(readerCancellationTokenSource.Token)
        if flush.IsCompletedSuccessfully then
          // Touch .Result so any synchronously-thrown exception still surfaces; we don't
          // care about the FlushResult fields on the success path.
          let _ = flush.Result
          ValueTask<Result<unit,Error>>(Ok())
        else
          // Fall back to the task builder only when the flush actually went async.
          ValueTask<Result<unit,Error>>(
            task {
              let! _ = flush
              return Ok()
            })
      else
        ValueTask<Result<unit,Error>>(Result.Error (Error.ConnectionError "no more data"))
    | Result.Error e ->
      ValueTask<Result<unit,Error>>(Result.Error e)

  member x.readMoreData () =
    let readResult = x.receive()
    if readResult.IsCompletedSuccessfully then
      // Synchronous read completion
      x.commitReceived readResult.Result
    else
      // Async path
      ValueTask<Result<unit,Error>>(
        task {
          let! received = readResult
          return! x.commitReceived received
        })

  /// True when the first buffered line is complete and is not an HTTP/1.x request
  /// line, e.g. the HTTP/2 prior-knowledge preface or garbage. Such input is not
  /// followed by an empty line, so it must be handed to the parser without waiting.
  member private x.firstLineIsNotHttp1 (buffer: ReadOnlySequence<byte>) : bool =
    match findMarker EOL buffer with
    | ValueNone -> false
    | ValueSome n when n < 8L -> true
    | ValueSome n ->
      // Scratch use of the line buffer: no request is being parsed while waiting.
      buffer.Slice(n - 8L, 8L).CopyTo(Span<byte>(readLineBuffer, 0, 8))
      match KnownVersions.tryMatch (ReadOnlySpan<byte>(readLineBuffer, 0, 8)) with
      | "HTTP/1.1" | "HTTP/1.0" -> false
      | _ -> true

  /// Check, without consuming input, whether the pipe already holds a complete
  /// request head (request line and headers up to the empty line) that fits the
  /// line buffer. Also returns true when waiting cannot help (read canceled,
  /// input completed, more buffered than the line buffer holds, or a first line
  /// that is not HTTP/1.x) so that the streaming parser takes over and reports
  /// the outcome as before. When this returns true, parsing the head completes
  /// synchronously in the common case.
  member x.requestHeadReady () : bool =
    let mutable rr = Unchecked.defaultof<ReadResult>
    if pipe.Reader.TryRead(&rr) then
      let buffer = rr.Buffer
      let ready =
        rr.IsCanceled || rr.IsCompleted
        || buffer.Length >= int64 readLineBuffer.Length
        || (findMarker HttpReader.EmptyLineMarker buffer).IsSome
        || x.firstLineIsNotHttp1 buffer
      if ready then pipe.Reader.AdvanceTo(buffer.Start)
      else pipe.Reader.AdvanceTo(buffer.Start, buffer.End)
      ready
    else
      false

  static member val private EmptyLineMarker : byte[] = [| 13uy; 10uy; 13uy; 10uy |]

  static member val internal headersTooLarge =
    InputDataError (Some 431, "Request Header Fields Too Large")

  /// True when `span` is a non-empty RFC 9110 §5.6.2 token.
  static member private isToken (span : ReadOnlySpan<byte>) : bool =
    let mutable ok = span.Length > 0
    let mutable i = 0
    while ok && i < span.Length do
      let b = span.[i]
      ok <-
        (b >= 0x61uy && b <= 0x7Auy) || (b >= 0x41uy && b <= 0x5Auy) || (b >= 0x30uy && b <= 0x39uy)
        || b = 0x21uy || (b >= 0x23uy && b <= 0x27uy) || b = 0x2Auy || b = 0x2Buy
        || b = 0x2Duy || b = 0x2Euy || b = 0x5Euy || b = 0x5Fuy || b = 0x60uy
        || b = 0x7Cuy || b = 0x7Euy
      i <- i + 1
    ok

  /// Inspect an already-available `ReadResult` for the marker and advance the
  /// pipe reader. Returns `ValueSome r` when the scan is terminal (marker found,
  /// failure, or end-of-stream) and `ValueNone` when more data is required.
  /// Pure with respect to async \u2014 no awaits, no allocations.
  member private x.tryScanRead (marker: byte[]) (select: SelectFunction) (rr: ReadResult)
      : ValueOption<Result<ScanResult,Error>> =
    if rr.IsCanceled then
      ValueSome(Result.Error(Error.ConnectionError "ReadAsync was canceled"))
    else
      let bufferSequence = rr.Buffer
      if rr.IsCompleted && bufferSequence.Length = 0L then
        pipe.Reader.AdvanceTo(bufferSequence.End)
        ValueSome(Result.Error(Error.ConnectionError "no more data"))
      else
        match findMarker marker bufferSequence with
        | ValueSome p when readLimited && p + marker.LongLength > readRemaining ->
          // The marker lies beyond the read budget (the declared body length).
          pipe.Reader.AdvanceTo(bufferSequence.Start, bufferSequence.End)
          ValueSome(Result.Ok(ScanResult.Error bodyOverrun))
        | ValueSome p ->
          let res = Aux.split bufferSequence p select
          match res with
          | Continue n ->
            consumeBudget (n + int64 marker.Length)
            pipe.Reader.AdvanceTo(bufferSequence.GetPosition(n + int64 marker.Length))
            ValueSome(Result.Ok(ScanResult.Found n))
          | FailWith s ->
            pipe.Reader.AdvanceTo(bufferSequence.Start, bufferSequence.End)
            ValueSome(Result.Ok(ScanResult.Error s))
        | ValueNone when readLimited && bufferSequence.Length >= readRemaining ->
          // The whole budget is buffered and holds no marker, so the marker
          // cannot end within it.
          pipe.Reader.AdvanceTo(bufferSequence.Start, bufferSequence.End)
          ValueSome(Result.Ok(ScanResult.Error bodyOverrun))
        | ValueNone ->
          let examinePosition = bufferSequence.Length - marker.LongLength
          if examinePosition > 0L then
            let _ = Aux.split bufferSequence examinePosition select
            consumeBudget examinePosition
            pipe.Reader.AdvanceTo(bufferSequence.GetPosition(examinePosition), bufferSequence.End)
          else
            pipe.Reader.AdvanceTo(bufferSequence.Start, bufferSequence.End)
          ValueNone

  /// Async fallback: pump the transport until `tryScanRead` produces a terminal
  /// result, an error occurs, or cancellation is requested.
  member private x.scanMarkerAsync (marker: byte[]) (select: SelectFunction)
      : Task<Result<ScanResult,Error>> =
    task {
      try
        let mutable scanResult = Result.Error(Error.ConnectionError "scanMarker: unreachable")
        let mutable keepGoing = true
        while keepGoing do
          match! x.readMoreData() with
          | Result.Error e ->
            scanResult <- Result.Error e
            keepGoing <- false
          | Ok () ->
            let mutable rr = Unchecked.defaultof<ReadResult>
            if pipe.Reader.TryRead(&rr) then
              match x.tryScanRead marker select rr with
              | ValueSome r ->
                scanResult <- r
                keepGoing <- false
              | ValueNone -> ()  // marker not yet present; pump again
        return scanResult
      with ex ->
        return Result.Error(Error.ConnectionError ex.Message)
    }

  /// Iterates over a BufferSegment list looking for a marker, data before the marker
  /// is sent to the function select. Returns synchronously when the marker is
  /// already present in the buffered data \u2014 the common case for HTTP/1.1 keep-alive
  /// where the next request's headers typically arrive in a single recv().
  member internal x.scanMarker (marker: byte[]) (select : SelectFunction)
      : ValueTask<Result<ScanResult,Error>> =
    let mutable rr = Unchecked.defaultof<ReadResult>
    if readLimited && readRemaining < marker.LongLength then
      // What is left of the budget cannot hold the marker. Reading on would wait
      // for input the client, having sent its whole body, will never send.
      ValueTask<Result<ScanResult,Error>>(Result.Ok(ScanResult.Error bodyOverrun))
    elif pipe.Reader.TryRead(&rr) then
      match x.tryScanRead marker select rr with
      | ValueSome r -> ValueTask<Result<ScanResult,Error>>(r)
      | ValueNone -> ValueTask<Result<ScanResult,Error>>(x.scanMarkerAsync marker select)
    else
      ValueTask<Result<ScanResult,Error>>(x.scanMarkerAsync marker select)

  /// Read the passed stream into buff until the marker (e.g. CRLF) is reached
  /// and returns the number of bytes consumed before the marker.
  ///
  /// This is now a thin adapter over `scanMarker`: since `scanMarker` no longer
  /// returns `NeedMore` to its caller (the internal async fallback pumps until
  /// the scan is terminal), we just translate `ScanResult` into an `int64`.
  /// When `scanMarker` completes synchronously \u2014 the common case for HTTP/1.1
  /// keep-alive where the next request's headers arrive in a single `recv()` \u2014
  /// the entire `readUntilPattern` call also completes synchronously without
  /// allocating a state-machine box.
  member x.readUntilPattern marker select : SocketOp<int64> =
    let scan = x.scanMarker marker select
    if scan.IsCompletedSuccessfully then
      match scan.Result with
      | Ok(ScanResult.Found a) -> ValueTask<Result<int64,Error>>(Ok a)
      | Ok(ScanResult.Error s) -> ValueTask<Result<int64,Error>>(Result.Error s)
      | Ok ScanResult.NeedMore -> ValueTask<Result<int64,Error>>(Ok 0L)  // unreachable: scanMarker pumps internally
      | Result.Error e -> ValueTask<Result<int64,Error>>(Result.Error e)
    else
      ValueTask<Result<int64,Error>>(
        task {
          match! scan with
          | Ok(ScanResult.Found a) -> return Ok a
          | Ok(ScanResult.Error s) -> return Result.Error s
          | Ok ScanResult.NeedMore -> return Ok 0L  // unreachable
          | Result.Error e -> return Result.Error e
        })

  /// Discard the next `n` bytes of input, pumping the transport as needed.
  member internal x.skip (n : int) : SocketOp<unit> =
    if readLimited && int64 n > readRemaining then
      ValueTask<Result<unit,Error>>(Result.Error bodyOverrun)
    else
    consumeBudget (int64 n)
    ValueTask<Result<unit,Error>>(
      task {
        let mutable remaining = int64 n
        let mutable result = Ok ()
        while remaining > 0L && Result.isOk result do
          let mutable rr = Unchecked.defaultof<ReadResult>
          let mutable haveData = pipe.Reader.TryRead(&rr)
          if not haveData then
            match! x.readMoreData() with
            | Result.Error e ->
              result <- Result.Error e
            | Ok () ->
              let! r = pipe.Reader.ReadAsync(readerCancellationTokenSource.Token)
              rr <- r
              haveData <- true
          if haveData then
            if rr.IsCanceled then
              result <- Result.Error(Error.ConnectionError "ReadAsync was canceled")
            else
              let bufferSequence = rr.Buffer
              let count = min remaining bufferSequence.Length
              pipe.Reader.AdvanceTo(bufferSequence.GetPosition(count))
              remaining <- remaining - count
              if count = 0L && rr.IsCompleted then
                result <- Result.Error(Error.ConnectionError "no more data")
        return result
      })

  /// Read a line from the stream, calling UTF8.toString on the bytes before the EOL marker
  member x.readLine () : SocketOp<string> = 
    ValueTask<Result<string,Error>>(
      task {
        let mutable offset = 0
        match! x.readUntilPattern EOL (fun a count ->
            if offset + count > readLineBuffer.Length then
              FailWith (InputDataError (Some 414, "Line Too Long"))
            else
              let source = a.Span.Slice(0,int count)
              let target = new Span<byte>(readLineBuffer,offset,int count)
              source.CopyTo(target)
              offset <- offset + int count
              Continue offset) with
        | Result.Error e ->
          return Result.Error e
        | Ok _ ->
          let result = Globals.UTF8.GetString(readLineBuffer, 0, offset)
          return Ok result
      })

  /// Decompose the request line held in the first `offset` bytes of `readLineBuffer`
  /// into (method, path, rawQuery, version).
  ///
  /// Allocation profile vs. the previous `readLine` + `parseUrl` pipeline:
  ///   - method: 0 allocations on the common path (interned via `KnownMethods.tryMatch`)
  ///   - version: 0 allocations on the common path (interned via `KnownVersions.tryMatch`)
  ///   - path: 1 string allocation (sliced directly from `readLineBuffer`)
  ///   - rawQuery: 1 string allocation only when '?' is present, otherwise `String.Empty`
  /// Previously the same data cost: 1 full-line UTF-8 string + 4 `Substring` allocations.
  member private x.parseRequestLine (offset: int) : Result<struct (string * string * string * string), Error> =
    // Walk the captured bytes once, locating the two ASCII spaces.
    let lineSpan = System.ReadOnlySpan<byte>(readLineBuffer, 0, offset)
    let firstSpace = lineSpan.IndexOf(0x20uy)
    if firstSpace <= 0 then
      Result.Error (InputDataError (Some 400, "Invalid first line"))
    else
      let afterMethod = lineSpan.Slice(firstSpace + 1)
      let secondSpaceRel = afterMethod.IndexOf(0x20uy)
      if secondSpaceRel <= 0 then
        Result.Error (InputDataError (Some 400, "Invalid first line"))
      else
        let methodSpan = lineSpan.Slice(0, firstSpace)
        let urlSpan = afterMethod.Slice(0, secondSpaceRel)
        let versionSpan = afterMethod.Slice(secondSpaceRel + 1)

        // Method: prefer interned; fall back to allocation only for unknowns.
        let knownMethod = KnownMethods.tryMatch methodSpan
        let methodStr =
          if not (isNull knownMethod) then knownMethod
          else System.Text.Encoding.ASCII.GetString(methodSpan)

        // Version: prefer interned; fall back to allocation only for unknowns.
        let knownVersion = KnownVersions.tryMatch versionSpan
        let versionStr =
          if not (isNull knownVersion) then knownVersion
          else System.Text.Encoding.ASCII.GetString(versionSpan)

        // Path / rawQuery: split on '?'. Path is materialised directly from
        // the byte buffer (one allocation). rawQuery only allocates when
        // the URL actually contains '?'.
        let queryRel = urlSpan.IndexOf(0x3Fuy)  // '?'
        if queryRel >= 0 then
          let pathStr = Globals.UTF8.GetString(urlSpan.Slice(0, queryRel))
          let queryStr = Globals.UTF8.GetString(urlSpan.Slice(queryRel + 1))
          Ok (struct (methodStr, pathStr, queryStr, versionStr))
        else
          let pathStr = Globals.UTF8.GetString(urlSpan)
          Ok (struct (methodStr, pathStr, System.String.Empty, versionStr))

  /// Read the HTTP request line directly from the byte buffer and decompose it
  /// into (method, path, rawQuery, version).
  member x.readRequestLine () : SocketOp<string * string * string * string> =
    ValueTask<Result<string * string * string * string, Error>>(
      task {
        let mutable offset = 0
        match! x.readUntilPattern EOL (fun a count ->
            if offset + count > readLineBuffer.Length then
              FailWith (InputDataError (Some 414, "Line Too Long"))
            else
              let source = a.Span.Slice(0, int count)
              let target = new Span<byte>(readLineBuffer, offset, int count)
              source.CopyTo(target)
              offset <- offset + int count
              Continue offset) with
        | Result.Error e ->
          return Result.Error e
        | Ok _ ->
          match x.parseRequestLine offset with
          | Ok (struct (methodStr, pathStr, queryStr, versionStr)) ->
            return Ok (methodStr, pathStr, queryStr, versionStr)
          | Result.Error e ->
            return Result.Error e
      })

  /// Parse the request line straight from the pipe when the whole line is already
  /// buffered and fits the line buffer, skipping the task machinery of
  /// `readRequestLine`. Returns ValueNone, consuming nothing, otherwise; the caller
  /// then falls back to `readRequestLine`.
  member x.tryReadRequestLineBuffered () : ValueOption<Result<struct (string * string * string * string), Error>> =
    let mutable rr = Unchecked.defaultof<ReadResult>
    if not (pipe.Reader.TryRead(&rr)) then
      ValueNone
    else
      let buffer = rr.Buffer
      let lineEnd = if rr.IsCanceled then ValueNone else findMarker EOL buffer
      match lineEnd with
      | ValueSome n when n <= int64 readLineBuffer.Length ->
        buffer.Slice(0L, n).CopyTo(Span<byte>(readLineBuffer))
        pipe.Reader.AdvanceTo(buffer.GetPosition(n + int64 EOL.Length))
        ValueSome (x.parseRequestLine (int n))
      | _ ->
        pipe.Reader.AdvanceTo(buffer.Start)
        ValueNone

  /// Parse a single header line held in `readLineBuffer` at [start, start + length).
  /// Returns the canonical lowercase name + the trimmed UTF-8 value with at most one
  /// string allocation per header (zero for the name when it is well-known).
  member private x.parseHeaderLine (start: int) (length: int) : Result<string * string, Error> =
    let lineSpan = System.ReadOnlySpan<byte>(readLineBuffer, start, length)
    let colonIdx = lineSpan.IndexOf(0x3Auy)
    if colonIdx <= 0 then
      Result.Error (InputDataError (Some 400, "Bad Request: Malformed Header"))
    else
      let nameSpan = lineSpan.Slice(0, colonIdx)
      // Trim leading SP/HTAB on value, trailing SP/HTAB on value.
      let offset = start + length
      let mutable vStart = start + colonIdx + 1
      while vStart < offset && (readLineBuffer.[vStart] = 0x20uy || readLineBuffer.[vStart] = 0x09uy) do
        vStart <- vStart + 1
      let mutable vEnd = offset
      while vEnd > vStart && (readLineBuffer.[vEnd - 1] = 0x20uy || readLineBuffer.[vEnd - 1] = 0x09uy) do
        vEnd <- vEnd - 1
      // Resolve the canonical lowercase name without allocating when possible.
      let knownName = KnownHeaders.tryMatch nameSpan
      // RFC 9112 §5.1: a field name is a token, so whitespace before the colon
      // ("Content-Length : 5") or a folded continuation line (obs-fold, starting
      // with SP/HTAB) is rejected with 400 rather than stored under a name that
      // differs from what an intermediary in front of us may have read.
      if isNull knownName && not (HttpReader.isToken nameSpan) then
        Result.Error (InputDataError (Some 400, "Bad Request: Malformed Header"))
      else
      let name =
        if not (isNull knownName) then
          knownName
        elif nameSpan.Length <= nameLowerBuffer.Length then
          let mutable i = 0
          while i < nameSpan.Length do
            let b = nameSpan.[i]
            nameLowerBuffer.[i] <- if b >= 65uy && b <= 90uy then b + 32uy else b
            i <- i + 1
          System.Text.Encoding.ASCII.GetString(nameLowerBuffer, 0, nameSpan.Length)
        else
          // Pathological long header name — fall back to allocation-heavy path.
          System.Text.Encoding.ASCII.GetString(nameSpan).ToLowerInvariant()
      let value =
        if vEnd > vStart then
          Globals.UTF8.GetString(readLineBuffer, vStart, vEnd - vStart)
        else
          System.String.Empty
      Ok (name, value)

  /// Read all headers from the stream, returning a list of (name, value) pairs.
  /// Names are returned lowercase. Optimized to avoid the per-header string
  /// allocations performed by the previous string-based parser:
  ///  - Reads each header line directly into the byte buffer (no UTF8.GetString of the whole line).
  ///  - Uses byte-span scanning for ':' and whitespace trimming.
  ///  - Returns interned lowercase strings for well-known header names (zero allocation for name).
  ///  - For unknown names, lowercases ASCII in a scratch buffer and allocates exactly one string.
  ///  - Allocates exactly one string for the value.
  member x.readHeaders() : SocketOp<List<string*string>> =
    let dest = new List<string*string>()
    x.readHeadersInto(dest)

  /// Read all headers into the supplied list. The caller is responsible for clearing
  /// the list before the call. This avoids allocating a new List per request when the
  /// caller is reusing a per-connection list.
  member x.readHeadersInto(headers: List<string*string>) : SocketOp<List<string*string>> =
    ValueTask<Result<List<string*string>,Error>>(
      task {
        let mutable flag = true
        let mutable result : Result<List<string*string>,Error> = Ok headers
        // Bytes of header lines read so far, CRLFs included, against
        // `Globals.maxRequestHeaderBytes`.
        let mutable total = 0
        while flag && (not cancellationToken.IsCancellationRequested) do
          let mutable offset = 0
          let! readResult =
            x.readUntilPattern EOL (fun a count ->
              if offset + count > readLineBuffer.Length || total + offset + count > Globals.maxRequestHeaderBytes then
                FailWith HttpReader.headersTooLarge
              else
                let source = a.Span.Slice(0, int count)
                let target = new Span<byte>(readLineBuffer, offset, int count)
                source.CopyTo(target)
                offset <- offset + int count
                Continue offset)
          match readResult with
          | Result.Error e ->
            flag <- false
            result <- Result.Error e
          | Ok _ ->
            total <- total + offset + EOL.Length
            if offset = 0 then
              // Empty line — end of headers
              flag <- false
            elif total > Globals.maxRequestHeaderBytes then
              flag <- false
              result <- Result.Error HttpReader.headersTooLarge
            else
              match x.parseHeaderLine 0 offset with
              | Ok kv -> headers.Add kv
              | Result.Error e ->
                flag <- false
                result <- Result.Error e
        return result
      })

  /// Parse all header lines and the terminating empty line straight from the pipe
  /// when that whole block is already buffered and fits the line buffer, skipping
  /// the per-line task and closure of `readHeadersInto`. Returns ValueNone,
  /// consuming nothing, otherwise; the caller then falls back to `readHeadersInto`.
  member x.tryReadHeadersBuffered (headers: List<string*string>) : ValueOption<Result<unit, Error>> =
    let mutable rr = Unchecked.defaultof<ReadResult>
    if not (pipe.Reader.TryRead(&rr)) then
      ValueNone
    else
      let buffer = rr.Buffer
      // Length of the header lines, each with its CRLF, before the empty line.
      let blockLength =
        if rr.IsCanceled || cancellationToken.IsCancellationRequested then ValueNone
        else
          match findMarker EOL buffer with
          | ValueSome 0L -> ValueSome 0L
          | _ ->
            match findMarker HttpReader.EmptyLineMarker buffer with
            | ValueSome p -> ValueSome (p + int64 EOL.Length)
            | ValueNone -> ValueNone
      match blockLength with
      | ValueSome n when n <= int64 readLineBuffer.Length ->
        let blockLength = int n
        buffer.Slice(0L, n).CopyTo(Span<byte>(readLineBuffer))
        pipe.Reader.AdvanceTo(buffer.GetPosition(n + int64 EOL.Length))
        let mutable result = Ok ()
        let mutable lineStart = 0
        while lineStart < blockLength do
          let lineLength = ReadOnlySpan<byte>(readLineBuffer, lineStart, blockLength - lineStart).IndexOf(ReadOnlySpan<byte>(EOL))
          match x.parseHeaderLine lineStart lineLength with
          | Ok kv ->
            headers.Add kv
            lineStart <- lineStart + lineLength + EOL.Length
          | Result.Error e ->
            result <- Result.Error e
            lineStart <- blockLength
        ValueSome result
      | _ ->
        pipe.Reader.AdvanceTo(buffer.Start)
        ValueNone

  /// Take a whole request head (request line, headers and the empty line) from the
  /// buffered input with a single pipe read: the head is copied into the line
  /// buffer once, parsed, and consumed with one advance. Heads that do not fit the
  /// line buffer, and anything that is not an HTTP/1.x request, are left untouched
  /// for the streaming parser (see `BufferedHead`).
  member internal x.tryReadRequestHead (headers: List<string*string>) : BufferedHead =
    let mutable rr = Unchecked.defaultof<ReadResult>
    if not (pipe.Reader.TryRead(&rr)) then
      HeadIncomplete
    else
      let buffer = rr.Buffer
      if rr.IsCanceled || rr.IsCompleted || cancellationToken.IsCancellationRequested then
        pipe.Reader.AdvanceTo(buffer.Start)
        HeadStreaming
      else
        match findMarker HttpReader.EmptyLineMarker buffer with
        | ValueSome p when p + int64 HttpReader.EmptyLineMarker.Length <= int64 readLineBuffer.Length ->
          // The request line and header lines, each with its CRLF.
          let headLength = int p + EOL.Length
          buffer.Slice(0L, int64 headLength).CopyTo(Span<byte>(readLineBuffer))
          let lineLength = ReadOnlySpan<byte>(readLineBuffer, 0, headLength).IndexOf(ReadOnlySpan<byte>(EOL))
          match x.parseRequestLine lineLength with
          | Ok (struct (rawMethod, path, _, httpVersion)) when
              not (httpVersion.StartsWith("HTTP/", StringComparison.Ordinal))
              || (rawMethod = "PRI" && path = "*") ->
            // Invalid versions and the HTTP/2 preface are handled by the streaming path.
            pipe.Reader.AdvanceTo(buffer.Start)
            HeadStreaming
          | parsedLine ->
            pipe.Reader.AdvanceTo(buffer.GetPosition(p + int64 HttpReader.EmptyLineMarker.Length))
            match parsedLine with
            | Result.Error e -> HeadFailed e
            | Ok line ->
              let mutable failure = ValueNone
              let mutable lineStart = lineLength + EOL.Length
              while lineStart < headLength do
                let length = ReadOnlySpan<byte>(readLineBuffer, lineStart, headLength - lineStart).IndexOf(ReadOnlySpan<byte>(EOL))
                match x.parseHeaderLine lineStart length with
                | Ok kv ->
                  headers.Add kv
                  lineStart <- lineStart + length + EOL.Length
                | Result.Error e ->
                  failure <- ValueSome e
                  lineStart <- headLength
              match failure with
              | ValueSome e -> HeadFailed e
              | ValueNone -> HeadParsed line
        | ValueSome _ ->
          pipe.Reader.AdvanceTo(buffer.Start)
          HeadStreaming
        | ValueNone ->
          if buffer.Length >= int64 readLineBuffer.Length || x.firstLineIsNotHttp1 buffer then
            pipe.Reader.AdvanceTo(buffer.Start)
            HeadStreaming
          else
            pipe.Reader.AdvanceTo(buffer.Start, buffer.End)
            HeadIncomplete

  /// Read the post data from the stream, given the number of bytes that makes up the post data.
  member x.readPostData (bytes : int) (select:ReadOnlyMemory<byte> -> int -> unit) : Task<unit> =
    // Use a while loop instead of let rec to avoid FS3511 warning
    task {
      let mutable remaining = bytes
      let mutable iterationCount = 0
      let mutable abort = false
      while remaining > 0 && not abort do
        iterationCount <- iterationCount + 1
        let remainingAtStart = remaining
        let mutable rr = Unchecked.defaultof<ReadResult>
        if not (pipe.Reader.TryRead(&rr)) then
          match! x.readMoreData() with
          | Result.Error _ ->
            abort <- true
          | Ok () ->
            let! r = pipe.Reader.ReadAsync(readerCancellationTokenSource.Token)
            rr <- r
        if not abort then
          if rr.IsCanceled then
            abort <- true
          else
            let bufferSequence = rr.Buffer
            if bufferSequence.Length > 0L then
              let segment = bufferSequence.First
              if segment.Length > remaining then
                select segment remaining
                consumeBudget (int64 remaining)
                pipe.Reader.AdvanceTo(bufferSequence.GetPosition(int64 remaining))
                remaining <- 0
              elif segment.Length > 0 then
                select segment segment.Length
                consumeBudget (int64 segment.Length)
                pipe.Reader.AdvanceTo(bufferSequence.GetPosition(int64 segment.Length))
                remaining <- remaining - segment.Length
              else
                // Pipe returned a non-empty ReadResult whose first
                // segment is empty (possible with multi-segment
                // ReadOnlySequence when the writer flushes a zero-byte
                // memory block). Advance past it to expose later
                // segments on the next iteration. Without this, the
                // loop would re-read the same empty segment forever
                // and pin a CPU core at 100%.
                pipe.Reader.AdvanceTo(bufferSequence.GetPosition(1L))
            else
              abort <- true  // No data, exit loop
        // Defence-in-depth against any other no-progress path: if an
        // iteration neither consumed bytes nor signalled abort, bail.
        // The caller (e.g. WebSocket.readBytes) re-checks the byte
        // count and surfaces a ConnectionError to the protocol layer.
        if not abort && remaining = remainingAtStart && iterationCount > bytes + 16 then
          abort <- true
    }

  member this.isDirty = 
    lock dirtyLock (fun () -> dirty)

  member this.init() =
    lock dirtyLock (fun () ->
      dirty <- true
      running <- true
    )
    readerCancellationTokenSource <- new Threading.CancellationTokenSource()

  // Return per-connection buffers to Suave's private pool when the reader is disposed.
  interface IDisposable with
    member this.Dispose() =
      Suave.Globals.BufferPool.returnArray readLineBuffer true
      Suave.Globals.BufferPool.returnArray nameLowerBuffer true
