namespace Suave

open System.Collections.Generic
open System.Runtime.CompilerServices
open System.Threading
open System.Threading.Tasks
open System.Threading.Tasks.Sources
open Suave.Utils
open Suave.Sockets

open System

#nowarn "3391"

module ByteConstants =

  // Pre-compute byte arrays as ReadOnlyMemory<byte> to avoid wrapping allocations
  let defaultContentTypeHeaderBytes = ReadOnlyMemory<byte>(ASCII.bytes "Content-Type: text/html\r\n")
  let serverHeaderBytes = ReadOnlyMemory<byte>(ASCII.bytes (Globals.ServerHeader + "\r\n"))

  let contentEncodingBytes = ReadOnlyMemory<byte>(ASCII.bytes "Content-Encoding: ")
  let contentLengthBytes = ReadOnlyMemory<byte>(ASCII.bytes "Content-Length: ")
  let EOL    =  ReadOnlyMemory<byte>(ASCII.bytes "\r\n")
  let EOLEOL =  ReadOnlyMemory<byte>(ASCII.bytes "\r\n\r\n")
  let connectionCloseBytes = ReadOnlyMemory<byte>(ASCII.bytes "Connection: close\r\n")
  let varyAcceptEncodingBytes = ReadOnlyMemory<byte>(ASCII.bytes "Vary: Accept-Encoding\r\n")

  /// Format an integer to ASCII bytes without allocating a string
  /// Uses Span<T> for zero-allocation number formatting
  let formatIntToBytes (value: int) : byte[] =
    // Allocate buffer on stack for formatting (max 11 chars for int32: "-2147483648")
    let charBuffer = Array.zeroCreate<char>(11)
    let charSpan = System.Span<char>(charBuffer)
    let mutable charsWritten = 0
    
    // Use TryFormat for zero-allocation integer formatting
    if value.TryFormat(charSpan, &charsWritten) then
      // Convert chars directly to ASCII bytes without intermediate string
      let result = Array.zeroCreate<byte>(charsWritten)
      for i = 0 to charsWritten - 1 do
        result.[i] <- byte charBuffer.[i]
      result
    else
      // Fallback (should never happen for int32)
      ASCII.bytes (value.ToString())

  let httpVersionBytes = ReadOnlyMemory<byte>(ASCII.bytes "HTTP/1.1 ")
  let spaceBytes = ReadOnlyMemory<byte>(ASCII.bytes " ")
  let dateBytes = ReadOnlyMemory<byte>(ASCII.bytes "\r\nDate: ")
  let colonBytes = ReadOnlyMemory<byte>(ASCII.bytes ": ")
  
  // Pre-computed status code bytes for common HTTP status codes
  let statusCode200 = ReadOnlyMemory<byte>(ASCII.bytes "200")
  let statusCode201 = ReadOnlyMemory<byte>(ASCII.bytes "201")
  let statusCode204 = ReadOnlyMemory<byte>(ASCII.bytes "204")
  let statusCode301 = ReadOnlyMemory<byte>(ASCII.bytes "301")
  let statusCode302 = ReadOnlyMemory<byte>(ASCII.bytes "302")
  let statusCode304 = ReadOnlyMemory<byte>(ASCII.bytes "304")
  let statusCode400 = ReadOnlyMemory<byte>(ASCII.bytes "400")
  let statusCode401 = ReadOnlyMemory<byte>(ASCII.bytes "401")
  let statusCode403 = ReadOnlyMemory<byte>(ASCII.bytes "403")
  let statusCode404 = ReadOnlyMemory<byte>(ASCII.bytes "404")
  let statusCode500 = ReadOnlyMemory<byte>(ASCII.bytes "500")
  let statusCode502 = ReadOnlyMemory<byte>(ASCII.bytes "502")
  let statusCode503 = ReadOnlyMemory<byte>(ASCII.bytes "503")
  
  // Pre-computed reason phrases for common status codes
  let reason200 = ReadOnlyMemory<byte>(ASCII.bytes "OK")
  let reason201 = ReadOnlyMemory<byte>(ASCII.bytes "Created")
  let reason204 = ReadOnlyMemory<byte>(ASCII.bytes "No Content")
  let reason301 = ReadOnlyMemory<byte>(ASCII.bytes "Moved Permanently")
  let reason302 = ReadOnlyMemory<byte>(ASCII.bytes "Found")
  let reason304 = ReadOnlyMemory<byte>(ASCII.bytes "Not Modified")
  let reason400 = ReadOnlyMemory<byte>(ASCII.bytes "Bad Request")
  let reason401 = ReadOnlyMemory<byte>(ASCII.bytes "Unauthorized")
  let reason403 = ReadOnlyMemory<byte>(ASCII.bytes "Forbidden")
  let reason404 = ReadOnlyMemory<byte>(ASCII.bytes "Not Found")
  let reason500 = ReadOnlyMemory<byte>(ASCII.bytes "Internal Server Error")
  let reason502 = ReadOnlyMemory<byte>(ASCII.bytes "Bad Gateway")
  let reason503 = ReadOnlyMemory<byte>(ASCII.bytes "Service Unavailable")
  
  // Pre-computed common header names as bytes
  let headerContentType = ReadOnlyMemory<byte>(ASCII.bytes "Content-Type")
  let headerContentLength = ReadOnlyMemory<byte>(ASCII.bytes "Content-Length")
  let headerConnection = ReadOnlyMemory<byte>(ASCII.bytes "Connection")
  let headerLocation = ReadOnlyMemory<byte>(ASCII.bytes "Location")
  let headerCacheControl = ReadOnlyMemory<byte>(ASCII.bytes "Cache-Control")
  let headerSetCookie = ReadOnlyMemory<byte>(ASCII.bytes "Set-Cookie")
  let headerAccept = ReadOnlyMemory<byte>(ASCII.bytes "Accept")
  let headerUserAgent = ReadOnlyMemory<byte>(ASCII.bytes "User-Agent")
  let headerHost = ReadOnlyMemory<byte>(ASCII.bytes "Host")
  let headerUpgrade = ReadOnlyMemory<byte>(ASCII.bytes "Upgrade")
  
  /// Canonical header name bytes, looked up case-insensitively without lowercasing.
  let knownHeaderBytes =
    let known = Dictionary<string, ReadOnlyMemory<byte>>(StringComparer.OrdinalIgnoreCase)
    for KeyValue (name, bytes) in
      [ KeyValuePair("content-type", headerContentType)
        KeyValuePair("content-length", headerContentLength)
        KeyValuePair("connection", headerConnection)
        KeyValuePair("location", headerLocation)
        KeyValuePair("cache-control", headerCacheControl)
        KeyValuePair("set-cookie", headerSetCookie)
        KeyValuePair("accept", headerAccept)
        KeyValuePair("user-agent", headerUserAgent)
        KeyValuePair("host", headerHost)
        KeyValuePair("upgrade", headerUpgrade) ] do
      known.[name] <- bytes
    known

  /// Get pre-computed header name bytes if available, otherwise convert
  let getHeaderBytes (headerName: string) =
    match knownHeaderBytes.TryGetValue headerName with
    | true, bytes -> bytes
    | false, _ -> ReadOnlyMemory(ASCII.bytes headerName)

  let isAscii (value : string) =
    let mutable ascii = true
    let mutable i = 0
    while ascii && i < value.Length do
      if int value.[i] > 0x7F then ascii <- false
      i <- i + 1
    ascii

  /// RFC 9110 §5.6.2 token characters, the only ones allowed in a header name.
  let private tokenChars =
    System.Buffers.SearchValues.Create(
      "!#$%&'*+-.^_`|~0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz".AsSpan())

  /// CR, LF and NUL, never allowed in a header value or reason phrase (RFC 9110 §5.5).
  let private lineBreakChars = System.Buffers.SearchValues.Create("\r\n\000".AsSpan())

  /// A header name that can be written as is: a non-empty token.
  let isValidHeaderName (name : string) =
    not (isNull name) && name.Length > 0 && name.AsSpan().IndexOfAnyExcept(tokenChars) < 0

  /// A header value or reason phrase that cannot end the line it is written on.
  let isValidFieldValue (value : string) =
    value.AsSpan().IndexOfAny(lineBreakChars) < 0

/// Runs an Async to completion as a ValueTask, for awaiting a WebPart from the
/// Task-based request pipeline. It behaves like `Async.StartImmediateAsTask` with the
/// default cancellation token (what `let!` on an Async in `task { }` uses), but reuses
/// one completion source and set of continuations instead of allocating a Task, a
/// TaskCompletionSource and continuation closures per request. A start that overlaps
/// a pending one falls back to `Async.StartImmediateAsTask`.
///
/// With `recover`, a failing computation continues with `recover ex` exactly as with
/// `async.TryWith(computation, recover)` - including treating a failure after
/// cancellation was requested as cancellation - without that wrapper's per-run
/// allocations. Failures of the recovery itself are not recovered.
[<Sealed>]
type internal AsyncCompletion<'T>(recover : (exn -> Async<'T>) option) =
  [<DefaultValue(false)>]
  val mutable private core : ManualResetValueTaskSourceCore<'T>
  [<DefaultValue(false)>]
  val mutable private pending : int
  [<DefaultValue(false)>]
  val mutable private recovering : bool
  [<DefaultValue(false)>]
  val mutable private token : CancellationToken
  [<DefaultValue(false)>]
  val mutable private onSuccess : 'T -> unit
  [<DefaultValue(false)>]
  val mutable private onError : exn -> unit
  [<DefaultValue(false)>]
  val mutable private onCancel : OperationCanceledException -> unit

  new () = AsyncCompletion<'T>(None)

  member private x.Fail (ex : exn) =
    match recover with
    | Some recover when not x.recovering ->
      if x.token.IsCancellationRequested then
        x.core.SetException(OperationCanceledException(x.token))
      else
        x.recovering <- true
        match (try Choice1Of2 (recover ex) with e -> Choice2Of2 e) with
        | Choice1Of2 recovery ->
          Async.StartWithContinuations(recovery, x.onSuccess, x.onError, x.onCancel, x.token)
        | Choice2Of2 e ->
          x.core.SetException e
    | _ ->
      x.core.SetException ex

  member x.Start (computation : Async<'T>) : ValueTask<'T> =
    if Interlocked.CompareExchange(&x.pending, 1, 0) <> 0 then
      let computation =
        match recover with
        | Some recover -> async.TryWith(computation, recover)
        | None -> computation
      ValueTask<'T>(Async.StartImmediateAsTask computation)
    else
      if isNull (box x.onSuccess) then
        x.onSuccess <- fun result -> x.core.SetResult result
        x.onError <- fun ex -> x.Fail ex
        x.onCancel <- fun ex -> x.core.SetException ex
      x.core.Reset()
      x.recovering <- false
      x.token <- Async.DefaultCancellationToken
      let completion = ValueTask<'T>(x, x.core.Version)
      Async.StartWithContinuations(computation, x.onSuccess, x.onError, x.onCancel, x.token)
      completion

  interface IValueTaskSource<'T> with
    member x.GetResult token =
      try x.core.GetResult token
      finally Volatile.Write(&x.pending, 0)
    member x.GetStatus token = x.core.GetStatus token
    member x.OnCompleted (continuation, state, token, flags) =
      x.core.OnCompleted(continuation, state, token, flags)

type HttpOutput(connection: Connection, runtime: HttpRuntime) =

  let mutable freshContext =
        { connection = connection
        ; runtime = runtime
        ; request = HttpRequest.empty
        ; userState = Globals.DictionaryPool.Get()
        ; response = HttpResult.empty }

  // The deferred request body of the response being produced, if any.
  let mutable pendingBodyOfResponse : RequestBody.IPendingBody = Unchecked.defaultof<_>

  let handleError =
    fun ex -> runtime.errorHandler ex "request failed" { HttpContext.empty with connection = connection; runtime = runtime }

  // Runs web parts with `executeTask`'s error handling built in.
  let webPartCompletion = AsyncCompletion<HttpContext option>(Some handleError)
  
  // Expose connection as a property to enable inlining of write methods
  member val Connection = connection with get

  /// Append a small ROM into the lineBuffer. Stays synchronous (no allocation) when the
  /// chunk fits; otherwise flushes and either re-appends or falls back to a direct write.
  /// This is the workhorse used by the response preamble assembly path.
  [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
  member inline private this.appendOrFlush (b : ReadOnlyMemory<byte>) : System.Threading.Tasks.ValueTask =
    let conn = this.Connection
    if conn.tryAppendSpan b.Span then
      System.Threading.Tasks.ValueTask.CompletedTask
    else
      System.Threading.Tasks.ValueTask(task {
        do! conn.flush()
        // After flush the buffer is empty; if the chunk fits, copy it; else write directly.
        if b.Length <= conn.lineBuffer.Length then
          b.Span.CopyTo(System.Span<byte>(conn.lineBuffer, 0, b.Length))
          conn.lineBufferCount <- b.Length
        else
          do! conn.asyncWriteBufferedBytes b
      })

  /// Append an int32 (formatted as decimal ASCII) into lineBuffer with auto-flush on overflow.
  [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
  member inline private this.appendIntOrFlush (value : int) : System.Threading.Tasks.ValueTask =
    let conn = this.Connection
    if conn.tryAppendInt value then
      System.Threading.Tasks.ValueTask.CompletedTask
    else
      System.Threading.Tasks.ValueTask(task {
        do! conn.flush()
        if not (conn.tryAppendInt value) then
          // Should never happen for int32 (max 11 bytes vs >=8KiB buffer) but be safe.
          do! conn.asyncWriteBufferedBytes (ByteConstants.formatIntToBytes value)
      })

  member inline this.writeContentType (headers : (string*string) list) =
    let mutable hasContentType = false
    for (x, _) in headers do
      if not hasContentType && System.String.Equals(x, "content-type", System.StringComparison.OrdinalIgnoreCase) then
        hasContentType <- true
    if hasContentType then
      System.Threading.Tasks.ValueTask.CompletedTask
    else
      this.appendOrFlush ByteConstants.defaultContentTypeHeaderBytes

  member inline this.writeContentLengthHeader (content : byte[]) (context : HttpContext) = task {
    match context.request.``method``, context.response.status.code with
    | (_, 100)
    | (_, 101)
    | (_, 204)
    // A 304 may only carry the Content-Length the 200 would have had (RFC
    // 9110 §8.6), which is not known here: `0` would make a cache replace the
    // stored length, so none is sent.
    | (_, 304)
    | (HttpMethod.CONNECT, 201)
    | (HttpMethod.CONNECT, 202)
    | (HttpMethod.CONNECT, 203)
    | (HttpMethod.CONNECT, 205)
    | (HttpMethod.CONNECT, 206) ->
      do! this.appendOrFlush ByteConstants.EOL
    | _ ->
      // Build "Content-Length: N\r\n\r\n" directly into lineBuffer. The whole sequence is
      // small (~24 bytes) and almost always fits, so we expect a single sync path.
      do! this.appendOrFlush ByteConstants.contentLengthBytes
      do! this.appendIntOrFlush content.Length
      do! this.appendOrFlush ByteConstants.EOLEOL
    }

  /// Response headers written by Suave itself, so not copied from the response.
  static member val private excludedHeaders = ["server";"date";"content-length"]
  static member val private excludedWhenHidden = ["date";"content-length"]

  /// Compare a header name against a lowercase-ASCII excluded name without allocating.
  static member inline private headerNameEqualsCI (a : string) (lowerB : string) : bool =
    System.String.Equals(a, lowerB, System.StringComparison.OrdinalIgnoreCase)

  /// Returns true if the given header name matches any name in the exclusion list (case-insensitive).
  /// Walks the list directly with pattern matching — no closure allocation, no enumerator.
  static member inline private isExcluded (name : string) (exclusions : string list) : bool =
    let mutable rest = exclusions
    let mutable found = false
    while not found && not (List.isEmpty rest) do
      match rest with
      | [] -> ()
      | h :: t ->
        if System.String.Equals(name, h, System.StringComparison.OrdinalIgnoreCase) then
          found <- true
        rest <- t
    found

  /// Write a single header (name + value) into the response buffer. Inlined into the
  /// list-walking loop to keep that loop allocation-free on the hot path.
  member private this.writeOneHeader (name : string) (value : string) = task {
    // Use pre-computed header name bytes when available
    let headerNameBytes = ByteConstants.getHeaderBytes name
    do! this.appendOrFlush headerNameBytes
    do! this.appendOrFlush ByteConstants.colonBytes
    // Fast path: detect pure-ASCII header value (very common) and bytewise copy directly
    // into lineBuffer along with the trailing CRLF — single synchronous block.
    let conn = this.Connection
    let mutable allAscii = true
    let mutable i = 0
    while allAscii && i < value.Length do
      if int value.[i] > 0x7F then allAscii <- false
      i <- i + 1
    if allAscii && conn.lineBufferCount + value.Length + 2 <= conn.lineBuffer.Length then
      let baseIdx = conn.lineBufferCount
      for j = 0 to value.Length - 1 do
        conn.lineBuffer.[baseIdx + j] <- byte value.[j]
      conn.lineBuffer.[baseIdx + value.Length] <- 0x0Duy
      conn.lineBuffer.[baseIdx + value.Length + 1] <- 0x0Auy
      conn.lineBufferCount <- baseIdx + value.Length + 2
    else
      do! conn.asyncWrite value
      do! this.appendOrFlush ByteConstants.EOL
  }

  /// Walk the response headers list directly via pattern matching. Compared to the previous
  /// implementation which iterated through the `seq<_>` interface and called `GetEnumerator()`,
  /// this avoids:
  ///   - enumerator allocation per response,
  ///   - boxing the list into IEnumerable on the call site,
  ///   - per-iteration closure allocations from `List.exists`.
  /// The cons cells of the input list already exist (the caller built them); we simply
  /// traverse them with no extra allocation.
  /// Write one ASCII header into lineBuffer when it fits; false (writing nothing)
  /// otherwise, leaving it to `writeOneHeader`. Produces the same bytes.
  member private this.tryWriteHeaderSync (name : string) (value : string) : bool =
    let conn = this.Connection
    let mutable nameBytes = ReadOnlyMemory<byte>.Empty
    let known = ByteConstants.knownHeaderBytes.TryGetValue(name, &nameBytes)
    let nameLength = if known then nameBytes.Length else name.Length
    let needed = nameLength + ByteConstants.colonBytes.Length + value.Length + ByteConstants.EOL.Length
    if conn.lineBufferCount + needed > conn.lineBuffer.Length
       || not (known || ByteConstants.isAscii name)
       || not (ByteConstants.isAscii value) then
      false
    else
      if known then
        conn.appendSpanUnsafe nameBytes.Span
      else
        let baseIdx = conn.lineBufferCount
        for j = 0 to name.Length - 1 do
          conn.lineBuffer.[baseIdx + j] <- byte name.[j]
        conn.lineBufferCount <- baseIdx + name.Length
      conn.appendSpanUnsafe ByteConstants.colonBytes.Span
      let baseIdx = conn.lineBufferCount
      for j = 0 to value.Length - 1 do
        conn.lineBuffer.[baseIdx + j] <- byte value.[j]
      conn.lineBufferCount <- baseIdx + value.Length
      conn.appendSpanUnsafe ByteConstants.EOL.Span
      true

  static member val private completedUnit : Task<unit> = Task.FromResult(())

  /// Write the headers synchronously while they fit in lineBuffer, which is the
  /// common case, and hand any remainder to the task-based loop.
  member this.writeHeaders (exclusions : string list) (headers : (string*string) list) : Task<unit> =
    let mutable rest = headers
    let mutable fits = true
    while fits && not (List.isEmpty rest) do
      let name, value = List.head rest
      if HttpOutput.isExcluded name exclusions || this.tryWriteHeaderSync name value then
        rest <- List.tail rest
      else
        fits <- false
    if List.isEmpty rest then HttpOutput.completedUnit
    else this.writeHeadersAsync exclusions rest

  member private this.writeHeadersAsync (exclusions : string list) (headers : (string*string) list) = task {
    let mutable rest = headers
    while not (List.isEmpty rest) do
      match rest with
      | [] -> ()
      | (name, value) :: tail ->
        if not (HttpOutput.isExcluded name exclusions) then
          do! this.writeOneHeader name value
        rest <- tail
    }

  /// Status code and reason bytes, pre-computed for common codes.
  static member private statusBytes (status : HttpStatus) : struct (ReadOnlyMemory<byte> * ReadOnlyMemory<byte>) =
    match status.code with
    | 200 -> struct (ByteConstants.statusCode200, ByteConstants.reason200)
    | 201 -> struct (ByteConstants.statusCode201, ByteConstants.reason201)
    | 204 -> struct (ByteConstants.statusCode204, ByteConstants.reason204)
    | 301 -> struct (ByteConstants.statusCode301, ByteConstants.reason301)
    | 302 -> struct (ByteConstants.statusCode302, ByteConstants.reason302)
    | 304 -> struct (ByteConstants.statusCode304, ByteConstants.reason304)
    | 400 -> struct (ByteConstants.statusCode400, ByteConstants.reason400)
    | 401 -> struct (ByteConstants.statusCode401, ByteConstants.reason401)
    | 403 -> struct (ByteConstants.statusCode403, ByteConstants.reason403)
    | 404 -> struct (ByteConstants.statusCode404, ByteConstants.reason404)
    | 500 -> struct (ByteConstants.statusCode500, ByteConstants.reason500)
    | 502 -> struct (ByteConstants.statusCode502, ByteConstants.reason502)
    | 503 -> struct (ByteConstants.statusCode503, ByteConstants.reason503)
    | code -> struct (ReadOnlyMemory(ASCII.bytes (code.ToString())), ReadOnlyMemory(ASCII.bytes status.reason))

  /// Status line + Date header + (optional) Server header is a small, fixed-shape block.
  /// Write it into lineBuffer in one shot when it fits; false (writing nothing) otherwise.
  member private this.tryWriteStatusLineSync (r : HttpResult) : bool =
    let struct (statusCodeBytes, reasonBytes) = HttpOutput.statusBytes r.status
    let conn = this.Connection
    let dateBytes = Globals.DateCache.getHttpDateBytes()
    let serverBytes = ByteConstants.serverHeaderBytes
    let estimated =
      ByteConstants.httpVersionBytes.Length
      + statusCodeBytes.Length + ByteConstants.spaceBytes.Length + reasonBytes.Length
      + ByteConstants.dateBytes.Length + dateBytes.Length + ByteConstants.EOL.Length
      + (if runtime.hideHeader then 0 else serverBytes.Length)
    if conn.lineBufferCount + estimated > conn.lineBuffer.Length then false
    else
      conn.appendSpanUnsafe ByteConstants.httpVersionBytes.Span
      conn.appendSpanUnsafe statusCodeBytes.Span
      conn.appendSpanUnsafe ByteConstants.spaceBytes.Span
      conn.appendSpanUnsafe reasonBytes.Span
      conn.appendSpanUnsafe ByteConstants.dateBytes.Span
      conn.appendSpanUnsafe (System.ReadOnlySpan<byte>(dateBytes))
      conn.appendSpanUnsafe ByteConstants.EOL.Span
      if not runtime.hideHeader then
        conn.appendSpanUnsafe serverBytes.Span
      true

  /// Status line when lineBuffer is too full: flush, then retry, and as a last resort
  /// (an extremely small lineBuffer) write it piece by piece.
  member private this.writeStatusLineAsync (r : HttpResult) = task {
    do! this.Connection.flush()
    if not (this.tryWriteStatusLineSync r) then
      let struct (statusCodeBytes, reasonBytes) = HttpOutput.statusBytes r.status
      do! this.appendOrFlush ByteConstants.httpVersionBytes
      do! this.appendOrFlush statusCodeBytes
      do! this.appendOrFlush ByteConstants.spaceBytes
      do! this.appendOrFlush reasonBytes
      do! this.appendOrFlush ByteConstants.dateBytes
      do! this.appendOrFlush (ReadOnlyMemory(Globals.DateCache.getHttpDateBytes()))
      do! this.appendOrFlush ByteConstants.EOL
      if not runtime.hideHeader then
        do! this.appendOrFlush ByteConstants.serverHeaderBytes
    }

  member this.writePreamble (response:HttpResult) = task {
    let r = response
    if not (this.tryWriteStatusLineSync r) then
      do! this.writeStatusLineAsync r

    if runtime.hideHeader then
      do! this.writeHeaders HttpOutput.excludedWhenHidden r.headers
    else
      do! this.writeHeaders HttpOutput.excludedHeaders r.headers
    // A 1xx response has no content (RFC 9110 §15.2), so no default
    // Content-Type either (e.g. the h2c `101 Switching Protocols`).
    // 1xx responses have no body, so no default Content-Type either.
    if r.status.code >= 200 then
      do! this.writeContentType r.headers
    }

  /// Synchronous fast path: assemble "Content-Length: N\r\n\r\n" plus the response body
  /// directly into `lineBuffer` in one shot. Returns true on success; the caller is
  /// responsible for flushing afterwards. Returns false (and leaves the buffer untouched)
  /// when the request is HEAD, the status code mandates a no-content-length form
  /// (100/101/204 and CONNECT 2xx), or the entire trailing block does not fit in the
  /// remaining `lineBuffer` capacity.
  ///
  /// The win over the generic `writeContentLengthHeader + asyncWriteBufferedBytes + flush`
  /// path is the elimination of three intervening `do!` checkpoints (each a
  /// state-machine MoveNext) for responses that already fit in `lineBuffer` \u2014 the
  /// overwhelmingly common case for plain-text/JSON API responses.
  [<MethodImpl(MethodImplOptions.AggressiveInlining)>]
  member internal this.tryWriteContentLengthAndBodyFast (content : byte[]) (context : HttpContext) : bool =
    let conn = this.Connection
    // Method/status gating mirrors writeContentLengthHeader's slow-path branch logic.
    let eligible =
      if context.request.``method`` = HttpMethod.HEAD then false
      else
        match context.request.``method``, context.response.status.code with
        | (_, 100) | (_, 101) | (_, 204) | (_, 304) -> false
        | (HttpMethod.CONNECT, 201)
        | (HttpMethod.CONNECT, 202)
        | (HttpMethod.CONNECT, 203)
        | (HttpMethod.CONNECT, 205)
        | (HttpMethod.CONNECT, 206) -> false
        | _ -> true
    if not eligible then false
    else
      // Reserve worst-case 11 ASCII digits for int32 to avoid a separate length check
      // on the formatted Content-Length value.
      let needed =
        ByteConstants.contentLengthBytes.Length
        + 11
        + ByteConstants.EOLEOL.Length
        + content.Length
      if conn.lineBufferCount + needed > conn.lineBuffer.Length then false
      else
        conn.appendSpanUnsafe ByteConstants.contentLengthBytes.Span
        // Capacity already reserved above; ignore the bool result.
        conn.tryAppendInt content.Length |> ignore
        conn.appendSpanUnsafe ByteConstants.EOLEOL.Span
        if content.Length > 0 then
          conn.appendSpanUnsafe (System.ReadOnlySpan<byte>(content))
        true

  /// Whether the response to this request may have a body: not for HEAD, nor
  /// for 1xx, 204 and 304 responses (RFC 9110 §6.4.1).
  static member private bodyAllowed (context : HttpContext) =
    let code = context.response.status.code
    context.request.``method`` <> HttpMethod.HEAD && code >= 200 && code <> 204 && code <> 304

  member this.writeContent writePreamble context content =
    match content with
    | Bytes b -> task {
      // Compression decision is fully synchronous; no Task allocation, no
      // accept-encoding parsing on the hot path when the body is too small or
      // the client did not negotiate an encoding.
      let struct (encoding, content : byte [], vary) = Compression.negotiate b context
      // The response could be compressed for another client: caches must key
      // it on Accept-Encoding.
      if vary then
        do! this.appendOrFlush ByteConstants.varyAcceptEncodingBytes
      match encoding with
      | Some n ->
        // Write Content-Encoding header without string concatenation
        do! this.Connection.asyncWrite "Content-Encoding: "
        do! this.Connection.asyncWriteLn (n.ToString())
        // http://www.w3.org/Protocols/rfc2616/rfc2616-sec14.html#sec14.13
        // https://tools.ietf.org/html/rfc7230#section-3.3.2
        do! this.writeContentLengthHeader content context
        if HttpOutput.bodyAllowed context && content.Length > 0 then
          do! this.Connection.asyncWriteBufferedBytes content
          do! this.Connection.flush()
        else
          do! this.Connection.flush()
      | None ->
        // Hot path: try to assemble "Content-Length: N\r\n\r\n" + body into lineBuffer
        // synchronously in one shot, bypassing the multiple `do!` checkpoints that the
        // appendOrFlush/asyncWriteBufferedBytes/flush sequence would otherwise generate.
        // Falls through to the generic path when the body doesn't fit, the status code
        // requires a no-content-length variant, or the request is HEAD.
        if this.tryWriteContentLengthAndBodyFast content context then
          do! this.Connection.flush()
        else
          // http://www.w3.org/Protocols/rfc2616/rfc2616-sec14.html#sec14.13
          // https://tools.ietf.org/html/rfc7230#section-3.3.2
          do! this.writeContentLengthHeader content context
          if HttpOutput.bodyAllowed context && content.Length > 0 then
            do! this.Connection.asyncWriteBufferedBytes content
            do! this.Connection.flush()
          else
            do! this.Connection.flush()
      }
    | SocketTask f -> task{
      do! f (this.Connection, context.response)
      // CRITICAL: Must flush lineBuffer after SocketTask to prevent data bleeding
      // in keep-alive scenarios. SocketTask is used for file transfers.
      do! this.Connection.flush()
      }
    | NullContent -> task {
        if writePreamble then
          do! this.writeContentLengthHeader [||] context
          do! this.Connection.flush()
        else
          do! this.Connection.flush()
           }

  member this.executeTask task =
    async.TryWith(task, handleError)

  /// The first header, or the reason phrase, that would break the response
  /// head: a name that is not a token, or CR, LF or NUL in a value. Null when
  /// the head is safe to write.
  static member internal invalidHeadField (r : HttpResult) : string =
    if not (ByteConstants.isValidFieldValue r.status.reason) then "reason phrase"
    else
      let mutable invalid = null
      let mutable rest = r.headers
      while isNull invalid && not (List.isEmpty rest) do
        let name, value = List.head rest
        if not (ByteConstants.isValidHeaderName name && ByteConstants.isValidFieldValue value) then
          invalid <- "header " + (if isNull name then "(null)" else name)
        rest <- List.tail rest
      invalid

  /// A response whose head would let a value end its line, and so inject
  /// headers or a whole response, is replaced by the error handler's answer, or
  /// by a bare 500 when that answer is invalid too.
  member private this.replaceInvalidResponse (newCtx : HttpContext) (field : string) = task {
    let ex = ArgumentException($"The response {field} contains a character not allowed in an HTTP header")
    let errorCtx = { newCtx with response = HttpResult.empty }
    let! handled =
      try runtime.errorHandler ex "invalid response header" errorCtx |> Async.StartImmediateAsTask
      with ex -> Task.FromResult None
    let fallback =
      { newCtx with
          response =
            { status = HTTP_500.status; headers = []; writePreamble = true
              content = Bytes (Globals.UTF8.GetBytes HTTP_500.message) } }
    return
      match handled with
      | Some ctx when ctx.response.writePreamble && isNull (HttpOutput.invalidHeadField ctx.response) -> ctx
      | _ -> fallback
  }

  member this.writeResponse (newCtx:HttpContext) : Task<unit> =
    if newCtx.response.writePreamble then
      let invalid = HttpOutput.invalidHeadField newCtx.response
      if isNull invalid then this.writeResponseUnchecked newCtx
      else
        task {
          let! replaced = this.replaceInvalidResponse newCtx invalid
          do! this.writeResponseUnchecked replaced
        }
    else this.writeResponseUnchecked newCtx

  member private this.writeResponseUnchecked (newCtx:HttpContext) =
    task{
      if newCtx.response.writePreamble then
        do! this.writePreamble newCtx.response
        if HttpOutput.shouldAnnounceClose newCtx then
          do! this.appendOrFlush ByteConstants.connectionCloseBytes
        do! this.writeContent true newCtx newCtx.response.content
      else
        do! this.writeContent false newCtx newCtx.response.content
        }

  /// Whether the connection persists after this response (RFC 9112 §9.3).
  /// Connection is a comma-separated list of options: an HTTP/1.1 connection
  /// persists unless it lists "close"; an HTTP/1.0 one only if it lists "keep-alive".
  static member private keepAlive (ctx : HttpContext) =
    let conn = ctx.request.headerOrNull "connection"
    let requested =
      if ctx.request.httpVersion.Equals("HTTP/1.1") then
        isNull conn || not (String.containsTokenOrdinalCI "close" conn)
      else
        not (isNull conn) && String.containsTokenOrdinalCI "keep-alive" conn
    // A web part that answers with `Connection: close` ends the connection
    // too, as the client has been told it will.
    requested && not (HttpOutput.responseCloses ctx.response.headers)

  /// True when the response's own Connection header lists "close".
  static member private responseCloses (headers : (string * string) list) =
    let mutable rest = headers
    let mutable closes = false
    while not closes && not (List.isEmpty rest) do
      let name, value = List.head rest
      if String.equalsOrdinalCI name "connection" && String.containsTokenOrdinalCI "close" value then
        closes <- true
      rest <- List.tail rest
    closes

  /// The response when no web part handled the request.
  static member val private notFound =
    { status = HTTP_404.status; headers = []; writePreamble = true
      content = Bytes (Globals.UTF8.GetBytes HTTP_404.message) }

  /// A server closing an HTTP/1.1 connection after the client sent "close"
  /// SHOULD say so (RFC 9112 §9.6), unless the web part already set Connection.
  static member private shouldAnnounceClose (ctx : HttpContext) =
    ctx.response.status.code >= 200
    && ctx.request.httpVersion.Equals("HTTP/1.1")
    && not (HttpOutput.keepAlive ctx)
    && not (ctx.response.headers |> List.exists (fun (k, _) -> String.equalsOrdinalCI k "connection"))

  member private this.finishWrite (written : Task<unit>) (ctx : HttpContext) : Task<Result<bool,Error>> =
    task {
      try
        do! written
        return Ok (HttpOutput.keepAlive ctx)
      with ex ->
        return Result.Error(Error.ConnectionError ex.Message)
    }

  /// With a body still on the connection that cannot be skipped after the
  /// response, the connection closes: the response says so (RFC 9112 §9.6).
  member private this.announceBodyClose (ctx : HttpContext) =
    let body = pendingBodyOfResponse
    if isNull (box body) || not body.ClosesConnection || HttpOutput.responseCloses ctx.response.headers then ctx
    else
      let headers = ctx.response.headers |> List.filter (fun (k, _) -> not (String.equalsOrdinalCI k "connection"))
      { ctx with response = { ctx.response with headers = ("Connection", "close") :: headers } }

  member private this.finishRun (webPartResult : ValueTask<HttpContext option>) : Task<Result<bool,Error>> =
    task {
      try
        match! webPartResult with
        | Some ctx ->
          let ctx = this.announceBodyClose ctx
          do! this.writeResponse ctx
          return Ok (HttpOutput.keepAlive ctx)
        | None ->
          // No web part handled the request: answer 404 rather than close
          // the connection without a response.
          let ctx = this.announceBodyClose { freshContext with response = HttpOutput.notFound }
          do! this.writeResponse ctx
          return Ok (HttpOutput.keepAlive ctx)
      with ex ->
        return Result.Error(Error.ConnectionError ex.Message)
    }

  /// `run` without a Task per request: completes synchronously when the web part
  /// and the response write do, which is the common case.
  member internal this.runValue (request:HttpRequest) (webPart : WebPart) : ValueTask<Result<bool,Error>> =
    this.runValueWith request webPart null

  /// `runValue` for a request whose body is still on the connection
  /// (`Globals.readRequestBodiesOnDemand`): `pendingBody`, when not null, is
  /// where `RequestBody` finds it.
  member internal this.runValueWith (request:HttpRequest) (webPart : WebPart) (pendingBody : RequestBody.IPendingBody) : ValueTask<Result<bool,Error>> =
    try
      freshContext.request <- request
      freshContext.userState.Clear()
      pendingBodyOfResponse <- pendingBody
      if not (isNull (box pendingBody)) then
        freshContext.userState.[RequestBody.userStateKey] <- box pendingBody
      let webPartResult = webPartCompletion.Start(webPart freshContext)
      if not webPartResult.IsCompletedSuccessfully then
        ValueTask<Result<bool,Error>>(this.finishRun webPartResult)
      else
        let ctx =
          match webPartResult.Result with
          | Some ctx -> ctx
          // No web part handled the request: answer 404 rather than close
          // the connection without a response.
          | None -> { freshContext with response = HttpOutput.notFound }
        let ctx = if isNull (box pendingBody) then ctx else this.announceBodyClose ctx
        let written = this.writeResponse ctx
        if written.IsCompletedSuccessfully then
          ValueTask<Result<bool,Error>>(Ok (HttpOutput.keepAlive ctx))
        else
          ValueTask<Result<bool,Error>>(this.finishWrite written ctx)
    with ex ->
      ValueTask<Result<bool,Error>>(Result.Error(Error.ConnectionError ex.Message))

  /// Check if the web part can perform its work on the current request. If it
  /// can't it will return None and the run method will return.
  member this.run (request:HttpRequest) (webPart : WebPart) : Task<Result<bool,Error>> =
    (this.runValue request webPart).AsTask()