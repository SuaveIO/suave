#nowarn "40"
#nowarn "3370"
namespace Suave

open System
open System.IO
open System.Collections.Generic
open System.Text

open Suave
open Suave.Utils
open Suave.Utils.Parsing
open Suave.Sockets
open Suave.Sockets.Control
open Suave.Sockets.SocketOp.Operators
open Suave.Utils.Bytes
open System.Threading
open System.Threading.Tasks
open ConnectionHealthChecker

/// How the body of an HTTP/1.x request is delimited (RFC 9112 §6.3).
[<Struct>]
type internal BodyFraming =
  | NoBody
  | Length of length : int64
  | Chunked

module internal RequestFraming =

  let private invalidContentLength =
    InputDataError (Some 400, "Bad Request: invalid Content-Length")

  /// Parses a Content-Length value, which is 1*DIGIT (RFC 9110 §8.6). Signs,
  /// spaces and other characters that `Convert.ToInt32` would accept are not.
  let tryParseContentLength (s : string) : int64 voption =
    if String.IsNullOrEmpty s || s.Length > 18 then ValueNone
    else
      let mutable n = 0L
      let mutable ok = true
      for c in s do
        if c >= '0' && c <= '9' then n <- n * 10L + int64 (int c - int '0')
        else ok <- false
      if ok then ValueSome n else ValueNone

  /// Parses the size of a chunk line (RFC 9112 §7.1): hex digits, optionally
  /// followed by whitespace and `;` chunk extensions, which are ignored.
  let tryParseChunkSize (line : string) : int64 voption =
    let semi = line.IndexOf ';'
    let size = (if semi >= 0 then line.Substring(0, semi) else line).TrimEnd(' ', '\t')
    if size.Length = 0 || size.Length > 15 then ValueNone
    else
      let mutable n = 0L
      let mutable ok = true
      for c in size do
        let digit =
          if c >= '0' && c <= '9' then int c - int '0'
          elif c >= 'a' && c <= 'f' then int c - int 'a' + 10
          elif c >= 'A' && c <= 'F' then int c - int 'A' + 10
          else -1
        if digit < 0 then ok <- false
        else n <- n * 16L + int64 digit
      if ok then ValueSome n else ValueNone

  /// Decides how the request body is framed from its Content-Length and
  /// Transfer-Encoding headers. Anything ambiguous is an error, since a front
  /// proxy that framed the message differently could otherwise smuggle a
  /// second request inside the body (RFC 9112 §6.1, §6.3, §11.2):
  ///   * Content-Length values (repeated headers or comma lists) must all be
  ///     the same number: 400 otherwise;
  ///   * Transfer-Encoding with Content-Length, or in an HTTP/1.0 request: 400;
  ///   * a Transfer-Encoding other than `chunked`: 501.
  let requestFraming (httpVersion : string) (headers : List<string*string>) : Result<BodyFraming, Error> =
    let mutable contentLength = ValueNone
    let mutable invalid = false
    let mutable transferEncoding : string = null
    for (name, value) in headers do
      if String.Equals(name, "content-length", StringComparison.Ordinal) then
        for part in value.Split ',' do
          match tryParseContentLength (part.Trim()) with
          | ValueSome n when contentLength.IsNone || contentLength.Value = n ->
            contentLength <- ValueSome n
          | _ ->
            invalid <- true
      elif String.Equals(name, "transfer-encoding", StringComparison.Ordinal) then
        transferEncoding <- if isNull transferEncoding then value else transferEncoding + "," + value
    if invalid then
      Result.Error invalidContentLength
    elif not (isNull transferEncoding) then
      if contentLength.IsSome then
        Result.Error (InputDataError (Some 400, "Bad Request: both Transfer-Encoding and Content-Length"))
      elif not (String.Equals(httpVersion, "HTTP/1.1", StringComparison.Ordinal)) then
        Result.Error (InputDataError (Some 400, "Bad Request: Transfer-Encoding in a request that is not HTTP/1.1"))
      else
        let codings =
          transferEncoding.Split ','
          |> Array.map (fun s -> s.Trim())
          |> Array.filter (fun s -> s.Length > 0)
        if codings.Length = 1 && String.equalsOrdinalCI codings.[0] "chunked" then Ok Chunked
        else Result.Error (InputDataError (Some 501, "Not Implemented: unsupported Transfer-Encoding"))
    else
      match contentLength with
      | ValueSome n -> Ok (Length n)
      | ValueNone -> Ok NoBody

/// Where a request body deferred by `Globals.readRequestBodiesOnDemand` is.
type internal PendingBodyState =
  /// No body is deferred (none, or read before the web parts ran).
  | NoPendingBody
  /// Not read yet.
  | Unread
  /// Being read through `RequestBody.tryStream`, or by `RequestBody.read`.
  | Streaming
  /// Read to its end.
  | BodyRead
  /// Reading it failed: the connection cannot carry another request.
  | BodyBroken

/// A read-only stream whose reads are `readSome buffer offset count`.
type internal ReadOnlyFuncStream(readSome : byte[] -> int -> int -> Task<int>) =
  inherit Stream()
  override _.ReadAsync(buffer : byte[], offset : int, count : int, _ : CancellationToken) = readSome buffer offset count
  override x.Read(buffer : byte[], offset : int, count : int) = (readSome buffer offset count).GetAwaiter().GetResult()
  override _.CanRead = true
  override _.CanSeek = false
  override _.CanWrite = false
  override _.Length = raise (NotSupportedException())
  override _.Position with get () = raise (NotSupportedException()) and set _ = raise (NotSupportedException())
  override _.Flush() = ()
  override _.Seek(_, _) = raise (NotSupportedException())
  override _.SetLength _ = raise (NotSupportedException())
  override _.Write(_, _, _) = raise (NotSupportedException())

type ConnectionFacade(connection: Connection, runtime: HttpRuntime, connectionPool: ConcurrentPool<ConnectionFacade>, tracker: ActiveConnectionTracker<ConnectionFacade>, cancellationToken: CancellationToken, webpart: WebPart) =

  static let mutable connectionIdCounter = 0L
  static let absentContentType : Choice<string,string> = Choice2Of2 "Key content-type was not present"
  let connectionId = Interlocked.Increment(&connectionIdCounter)

  let httpOutput = new HttpOutput(connection,runtime)

  let reader = connection.reader

  // Per-connection pooled collections. These are allocated once when the ConnectionFacade
  // is created and then cleared (not reallocated) at the start of every request. Because a
  // ConnectionFacade processes one request at a time on its connection, this is safe.
  // Webparts must not retain references to a request's collections beyond the request's
  // own task — Suave never has and never did promise that.
  let files = List<HttpUpload>()
  // Temp files created by the built-in upload writer for the current request. They
  // are deleted once the response has been written (see `deleteTempFiles`); paths
  // produced by a user-supplied `filePartSink` are the sink's business and are not
  // tracked here.
  let tempFiles = List<string>()
  let multiPartFields = List<string*string>()
  let requestHeaders = List<string*string>()
  let mutable _rawForm : byte array = [||]
  // The request head taken by `requestLoop`. A field rather than a local: assigned
  // across awaits inside try/with, a local would be boxed into a ref cell per request.
  let mutable pendingHead = HeadIncomplete

  // Deadline for receiving the next request head, as an Environment.TickCount64
  // value; 0 when none is armed. Checked once a second by the pool's sweeper
  // (see `Tcp.createPools`), which shuts the connection down once it passes.
  // Arming is a plain write; disarming and expiring take `deadlineLock`, so
  // that once `disarmDeadline` returns the sweeper can no longer shut down this
  // connection for a deadline it found expired before.
  let mutable headDeadline = 0L
  let deadlineLock = obj()
  // True while armed for `Globals.keepAliveTimeout` (no byte of the next
  // request yet) rather than `Globals.requestHeadTimeout`.
  let mutable waitingIdle = false
  // While a request body is read: `reader.bytesReceived` when its deadline was
  // armed, so the sweeper can extend the deadline by the bytes received since
  // (`Globals.minRequestBodyDataRate`). -1 otherwise.
  let mutable bodyBytesBase = -1L
  // A body deferred by `Globals.readRequestBodiesOnDemand`: how it is framed,
  // its content type, whether the client waits for `100 Continue` (not sent
  // yet), how much of a Content-Length body is left, and where it is.
  let mutable bodyFraming = NoBody
  let mutable bodyContentType = absentContentType
  let mutable bodyExpectsContinue = false
  let mutable bodyRemaining = 0L
  let mutable bodyState = NoPendingBody
  // True when the connection closes after answering a request whose body was
  // not read to its end, so the client may still be sending it.
  let mutable lingerOnClose = false

  let readFilePart boundary (headerParams : Dictionary<string,string>) fieldName contentType : SocketOp<HttpUpload option> =
    // Extract the filename from header params BEFORE opening any stream so that sink
    // implementations receive the final file name when their factory is called.
    let filenameResult =
      match headerParams.TryLookup "filename*" with
      | Choice1Of2 _filename ->
        let ix = _filename.IndexOf "''"
        if ix > 0 then
          let enc = _filename.Substring(0,ix).ToLowerInvariant()
          if enc = "utf-8" then
            let filename = Net.WebUtility.UrlDecode(_filename.Substring(ix + 2))
            Ok filename
          else
            Result.Error (InputDataError (None, "Unsupported filename encoding: '" + enc + "'"))
        else
          Result.Error (InputDataError (None, "Invalid filename encoding"))
      | Choice2Of2 _ ->
        match headerParams.TryLookup "filename" |> Choice.map (String.trimc '"') with
        | Choice1Of2 fn -> Ok fn
        | Choice2Of2 _ -> Result.Error (InputDataError (None, "Key 'filename' was not present in 'content-disposition'"))

    match filenameResult with
    | Result.Error e ->
      ValueTask<Result<HttpUpload option,Error>>(Task.FromResult(Result.Error e))
    | Ok filename ->

    // Build a FilePartWriter: either from the user-supplied sink or the built-in temp-file writer.
    let writer =
      match runtime.filePartSink with
      | Some sink ->
        sink fieldName filename contentType
      | None ->
        MultipartBody.tempFileWriter tempFiles fieldName filename contentType

    // Read the part body into the writer's stream, tracking the number of bytes written.
    let readFileDataHelper () =
      let mutable bytesWritten = 0L
      let readOp = reader.readUntilPattern (ASCII.bytes (eol + boundary)) (fun x y ->
        do writer.stream.Write(x.Span.Slice(0,y))
        bytesWritten <- bytesWritten + int64 y
        Continue 0)
      let readTask = readOp.AsTask()

      readTask.ContinueWith(fun (ante: System.Threading.Tasks.Task<_>) ->
        try
          let result = ante.Result
          writer.stream.Dispose()
          (result, bytesWritten, false, "")
        with ex ->
          writer.stream.Dispose()
          (Unchecked.defaultof<_>, 0L, true, ex.Message)
      ) : Task<_>

    let mainTask =
      readFileDataHelper().ContinueWith(fun (ante: System.Threading.Tasks.Task<_>) ->
        let (readResult, bytesWritten, exceptionOccurred, exceptionMsg) = ante.Result

        if exceptionOccurred then
          writer.onError()
          Task.FromResult(Result.Error (InputDataError (None, $"Error reading file part: {exceptionMsg}")))
        else
          match readResult with
          | Result.Error e ->
            writer.onError()
            Task.FromResult(Result.Error e)
          | Ok _ ->
            if MultipartBody.isUnselectedFile filename bytesWritten then
              writer.onError()
              Task.FromResult(Ok None)
            else
              let upload = writer.onSuccess()
              Task.FromResult(Ok (Some upload))
      ).Unwrap()

    ValueTask<Result<HttpUpload option,Error>>(mainTask)

  let parseMultipartMixed fieldName boundary : SocketOp<unit> =
    let rec loop () : SocketOp<unit> = socket {
      let! firstLine = reader.readLine()

      if firstLine.Equals("--") then
        return ()
      else
        let! partHeaders = reader.readHeaders()

        let! (contentDisposition : string) =
          (partHeaders @@ "content-disposition")
          @|! (None, "Missing 'content-disposition'")

        let headerParams = headerParams contentDisposition
        match partHeaders @@ "content-type" with
        | Choice2Of2 _ when not (MultipartBody.hasFileName headerParams) ->
          use mem = new MemoryStream()
          let! a =
            reader.readUntilPattern (ASCII.bytes(eol + boundary)) (fun x y -> 
                mem.Write(x.Span.Slice(0,y))
                Continue 0
              )
          let byts = mem.ToArray()
          multiPartFields.Add (fieldName, Globals.UTF8.GetString(byts, 0, byts.Length))
          return! loop ()

        | contentType ->
          let contentType = contentType |> Choice.orDefault MultipartBody.defaultContentType
          let! res = readFilePart boundary headerParams fieldName contentType
          res |> Option.iter files.Add
          return! loop ()
      }
    loop ()

  /// Parses multipart data from the stream, feeding it into the HttpRequest's property Files.
  let parseMultipart (boundary:string) : SocketOp<unit> =
    let parsePart () = socket {
        let! partHeaders = reader.readHeaders()

        let! (contentDisposition : string) =
          (partHeaders @@ "content-disposition")
          @|! (None, "Missing 'content-disposition'")

        let headerParams = headerParams contentDisposition

        let! _ =
          (headerParams.TryLookup "form-data" |> Choice.map (String.trimc '"'))
          @|! (None, "Key 'form-data' was not present in 'content-disposition'")

        let! fieldName =
          (headerParams.TryLookup "name" |> Choice.map (String.trimc '"'))
          @|! (None, "Key 'name' was not present in 'content-disposition'")

        match partHeaders @@ "content-type" with
        | Choice1Of2 x when String.startsWith "multipart/mixed" x ->
          let subboundary = "--" + parseBoundary x
          do! parseMultipartMixed fieldName subboundary
          do! reader.skip boundary.Length

        | contentType when MultipartBody.hasFileName headerParams ->
          let contentType = contentType |> Choice.orDefault MultipartBody.defaultContentType
          let! res = readFilePart boundary headerParams fieldName contentType
          res |> Option.iter files.Add

        | Choice1Of2 _ | Choice2Of2 _ ->
          use mem = new MemoryStream()
          let! a =
            reader.readUntilPattern (ASCII.bytes (eol + boundary)) (fun x y ->
              mem.Write(x.Span.Slice(0,y))
              Continue 0
            )
          let byts = mem.ToArray()
          let str =  Globals.UTF8.GetString(byts, 0, byts.Length)
          multiPartFields.Add(fieldName,str)
          return ()
      }

    // The two bytes after a delimiter: "--" closes the body, CRLF starts another
    // part. Read as bytes rather than as a line because the closing delimiter
    // need not be followed by a CRLF (RFC 2046 §5.1.1); whatever follows it
    // within Content-Length is skipped by `parsePostData`.
    let readDelimiterSuffix () : SocketOp<string> =
      ValueTask<Result<string,Error>>(
        task {
          if reader.readLimitRemaining < 2L then
            return Result.Error (InputDataError (Some 400, "Bad Request: Invalid multipart format"))
          else
            let suffix = Array.zeroCreate<byte> 2
            let mutable got = 0
            do! reader.readPostData 2 (fun a count ->
                  a.Span.Slice(0, count).CopyTo(Span<byte>(suffix, got, count))
                  got <- got + count)
            if got <> 2 then
              return Result.Error (ConnectionError "short read on multipart body")
            else
              return Ok (Globals.UTF8.GetString suffix)
        })

    let nexPart () = socket{
        do! parsePart ()
        let! suffix = readDelimiterSuffix ()
        return suffix
    }

    let parsePartLoop () = task{
      let mutable parsing = true
      let mutable error = false
      let mutable result =  Ok()
      while parsing && not error && not(cancellationToken.IsCancellationRequested) do
        let! nextPartResult = (nexPart()).AsTask()
        match nextPartResult with
        | Ok suffix ->
          if suffix = "--" then
            // reached end boundary
            parsing <- false
          else if suffix <> "\r\n" then
            result <- Result.Error(InputDataError (Some 400, "Bad Request: Invalid multipart format"))
            error <- true
        | Result.Error e ->
          result <- Result.Error e
          error <- true
      if error then
        return result
      else
        return Ok()
    }

    // Skips to the first delimiter: a preamble before it is ignored (RFC 2046
    // §5.1.1), as `MultipartBody` does.
    let skipToFirstDelimiter () : SocketOp<unit> =
      ValueTask<Result<unit,Error>>(
        task {
          match! reader.readUntilPattern (ASCII.bytes boundary) (fun _ _ -> Continue 0) with
          | Ok _ -> return Ok ()
          | Result.Error (InputDataError _) ->
            return Result.Error (InputDataError (Some 400, "Bad Request: No multipart boundary found"))
          | Result.Error e -> return Result.Error e
        })

    socket {
      do! skipToFirstDelimiter ()
      let! suffix = readDelimiterSuffix ()
      match suffix with
      | "--" -> return () // no parts
      | "\r\n" -> return! SocketOp.ofTask (parsePartLoop ())
      | _ -> return! SocketOp.abort (InputDataError (Some 400, "Bad Request: Invalid multipart format"))
    }

  /// Reads raw POST data
  let getRawPostData contentLength =
    ValueTask<Result<byte[],Error>>(
      task {
        let mutable offset = 0
        let rawForm = Array.zeroCreate contentLength
        do! reader.readPostData contentLength (fun a count ->
            let source = a.Span.Slice(0,count)
            let target = new Span<byte>(rawForm, offset, count)
            source.CopyTo(target)
            offset <- offset + count)
        if offset = contentLength then
          return Ok rawForm
        else
          // readPostData aborts silently on EOF / cancellation. Without this
          // check the caller would observe a successfully-parsed request whose
          // body is silently truncated and zero-padded.
          return Result.Error (ConnectionError (sprintf "short read on request body: expected %d bytes, got %d" contentLength offset))
      })

  /// Reads a `Transfer-Encoding: chunked` request body (RFC 9112 §7.1) of at
  /// most `maxContentLength` decoded bytes. Chunk extensions and trailer
  /// fields are read and discarded.
  let readChunkedBody (maxContentLength : int) : Task<Result<byte[],Error>> =
    task {
      use body = new MemoryStream()
      let mutable result = Ok ()
      let mutable reading = true
      while reading do
        match! reader.readLine() with
        | Result.Error e ->
          result <- Result.Error e
          reading <- false
        | Ok line ->
          match RequestFraming.tryParseChunkSize line with
          | ValueNone ->
            result <- Result.Error (InputDataError (Some 400, "Bad Request: invalid chunk size"))
            reading <- false
          | ValueSome 0L ->
            // Last chunk: the trailer section ends with an empty line.
            let trailers = List<string*string>()
            match! reader.readHeadersInto trailers with
            | Result.Error e -> result <- Result.Error e
            | Ok _ -> ()
            reading <- false
          | ValueSome size when body.Length + size > int64 maxContentLength ->
            result <- Result.Error (InputDataError (Some 413, "Payload too large"))
            reading <- false
          | ValueSome size ->
            let size = int size
            let mutable got = 0
            do! reader.readPostData size (fun a count ->
                  body.Write(a.Span.Slice(0, count))
                  got <- got + count)
            if got <> size then
              result <- Result.Error (ConnectionError "short read on chunked request body")
              reading <- false
            else
              // The chunk data is followed by CRLF.
              match! reader.readLine() with
              | Ok "" -> ()
              | Ok _ ->
                result <- Result.Error (InputDataError (Some 400, "Bad Request: invalid chunk"))
                reading <- false
              | Result.Error e ->
                result <- Result.Error e
                reading <- false
      match result with
      | Ok () -> return Ok (body.ToArray())
      | Result.Error e -> return Result.Error e
    }

  member val Connection = connection with get,set
  member val Runtime = runtime with get,set
  member val ConnectionId = connectionId with get
  /// The web part used to serve requests on this connection. Exposed so that
  /// protocol upgrade handlers (e.g. h2c) can drive their own request loop
  /// using the same web part as the HTTP/1.1 keep-alive loop.
  member val Webpart : WebPart = webpart with get

  /// Optional hook invoked when an incoming HTTP/1.1 request asks to upgrade
  /// to HTTP/2 cleartext (h2c) per RFC 7540 §3.2. When set, the hook owns
  /// the connection from this point forward (it is responsible for writing
  /// the 101 Switching Protocols response and then driving the HTTP/2
  /// protocol). Returning `Ok false` terminates the HTTP/1.1 keep-alive
  /// loop; any error is propagated to `accept`.
  ///
  /// The hook is registered by `Suave.Http2.H2cUpgrade.register` from
  /// `Tcp.fs` at server startup so that `ConnectionFacade.fs` need not
  /// take a forward dependency on `Http2.fs` (which is compiled later).
  static member val Http2UpgradeHandler
    : (ConnectionFacade -> HttpRequest -> Task<Result<bool, Error>>) option = None
    with get, set

  /// Optional hook invoked when an incoming cleartext connection opens with
  /// the HTTP/2 connection preface ("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n") per
  /// RFC 7540 §3.4 (prior-knowledge mode). When set, the hook owns the
  /// connection from this point forward: it must consume the remainder of
  /// the preface (the request line "PRI * HTTP/2.0\r\n" has already been
  /// read by `readRequest`) and drive the HTTP/2 protocol. Returning
  /// `Ok false` terminates the HTTP/1.1 keep-alive loop; any error is
  /// propagated to `accept`.
  ///
  /// The hook is registered by `Suave.Http2.H2cPriorKnowledge.register`
  /// from `Tcp.fs` at server startup so that `ConnectionFacade.fs` need
  /// not take a forward dependency on `Http2.fs` (which is compiled later).
  static member val Http2PriorKnowledgeHandler
    : (ConnectionFacade -> Task<Result<bool, Error>>) option = None
    with get, set

  member this.parsePostData maxContentLength (contentLengthHeader : Choice<string,_>) (contentTypeHeader:Choice<string,_>) : SocketOp<unit> =
    // Hot-path version: a direct task { } that hand-binds Result values instead of routing
    // through the socket { } CE. Only the cold multipart path still uses socket { }.
    ValueTask<Result<unit,Error>>(
      task {
        match contentLengthHeader with
        | Choice2Of2 _ -> return Ok ()
        | Choice1Of2 contentLengthString ->
          match RequestFraming.tryParseContentLength contentLengthString with
          | ValueNone ->
            return Result.Error (InputDataError (Some 400, "Bad Request: invalid Content-Length"))
          | ValueSome contentLength when contentLength > int64 maxContentLength ->
            return Result.Error (InputDataError (Some 413, "Payload too large"))
          | ValueSome contentLength ->
            let contentLength = int contentLength
            match contentTypeHeader with
            | Choice1Of2 ce when String.startsWith "multipart/form-data" ce && parseBoundary ce = "" ->
              return Result.Error (InputDataError (Some 400, "Bad Request: Missing multipart boundary"))
            | Choice1Of2 ce when String.startsWith "multipart/form-data" ce ->
              let boundary = "--" + parseBoundary ce
              // The multipart parser reads up to delimiters rather than a byte
              // count, so bound it by Content-Length: it fails with 400 instead of
              // reading past the body (into the next request, or for as long as
              // the client keeps sending), and what follows the closing delimiter
              // within the body is skipped so the next request starts at the
              // right byte.
              reader.setReadLimit (int64 contentLength)
              try
                // Cold path: keep the socket { } CE for multipart; we don't try to optimize it here.
                let! mp = (parseMultipart boundary).AsTask()
                match mp with
                | Ok () when reader.readLimitRemaining > 0L ->
                  let! skipped = (reader.skip (int reader.readLimitRemaining)).AsTask()
                  return skipped
                | _ ->
                  return mp
              finally
                reader.clearReadLimit()
            | _ ->
              // application/x-www-form-urlencoded and everything else read raw bytes.
              let! raw = (getRawPostData contentLength).AsTask()
              match raw with
              | Ok rawForm ->
                _rawForm <- rawForm
                return Ok ()
              | Result.Error e ->
                return Result.Error e
      })

  /// Streaming request reader. Besides reading a request from scratch, it finishes
  /// requests whose request line (`line`) and possibly headers (`headersRead`) were
  /// already parsed from the buffer by `readRequest` but that need further I/O.
  member private this.readRequestAsync (line : (string * string * string * string) voption) (headersRead : bool) : Task<Result<HttpRequest,Error>> =
    // We deliberately avoid the socket { } CE here because each of its binds wraps a
    // task in a ValueTask and forces .AsTask() boxing on every let!. Instead we run a
    // single task { } and hand-bind the Result returned by each step.
    task {
      let! firstLineRes =
        match line with
        | ValueSome line -> ValueTask<Result<string * string * string * string, Error>>(Ok line)
        | ValueNone -> reader.readRequestLine()
      match firstLineRes with
      | Result.Error e -> return Result.Error e
      | Ok (rawMethod, path, rawQuery, httpVersion) ->

      // RFC 7230 §3.1.1: a conforming HTTP/1.x or HTTP/2 request line ends
      // in an "HTTP/x.y" version token. If the parsed token does not start
      // with "HTTP/", the bytes we just read are not an HTTP/1.x request
      // and the connection is most plausibly a misbehaving HTTP/2 client
      // (e.g. h2spec http2/3.5/2 sends the literal "INVALID CONNECTION
      // PREFACE\r\n\r\n" on a fresh TCP connection without negotiating an
      // h2c upgrade). Send a best-effort HTTP/2 GOAWAY(PROTOCOL_ERROR)
      // so HTTP/2 clients observe the protocol error, then close the
      // connection silently — the `_ -> ()` branch of
      // `exitHttpLoopWithError` suppresses the 400 response that would
      // otherwise be sent back as HTTP/1.1 bytes (and which h2spec
      // misparses as a truncated HTTP/2 frame, reporting "unexpected EOF").
      if not (httpVersion.StartsWith("HTTP/", StringComparison.Ordinal)) && not runtime.http2Enabled then
        // Without HTTP/2 there is no HTTP/2 client to tell: plain 400.
        return Result.Error (InputDataError (None, "Invalid HTTP version"))
      elif not (httpVersion.StartsWith("HTTP/", StringComparison.Ordinal)) then
        let goAwayBytes : byte[] =
          // 9-byte frame header (length=8, type=GOAWAY=7, flags=0, stream id=0)
          // followed by an 8-byte payload (last_stream_id=0, error_code=PROTOCOL_ERROR=1).
          [| 0uy; 0uy; 8uy
             7uy
             0uy
             0uy; 0uy; 0uy; 0uy
             0uy; 0uy; 0uy; 0uy
             0uy; 0uy; 0uy; 1uy |]
        try
          let writeVt = connection.transport.write(Memory<byte>(goAwayBytes))
          let! _ = writeVt.AsTask()
          let flushVt = connection.transport.flush()
          let! _ = flushVt.AsTask()
          ()
        with ex ->
          // Best-effort: the peer is not necessarily speaking HTTP/2, so a
          // failed write is expected for plain noise. Surface it at debug
          // level so future preface-related regressions are observable.
          if Globals.verbose then
            Globals.writeMessage $"Suave.Http2: failed to write GOAWAY for invalid HTTP version: {ex.Message}"
        return Result.Error
          (ConnectionError ("Invalid HTTP version: " + httpVersion))
      else

      // RFC 7540 §3.4: prior-knowledge HTTP/2 cleartext clients open the
      // connection with the 24-byte preface beginning with the literal
      // request line "PRI * HTTP/2.0\r\n". No legitimate HTTP/1.1 request
      // can have this exact (method, target, version) triple, so it is a
      // reliable in-band signal that we should switch to HTTP/2 framing.
      // We surface it to `processRequest` as a sentinel `HttpRequest` —
      // headers are not read (the next 8 preface bytes "\r\nSM\r\n\r\n"
      // are consumed by the prior-knowledge handler, not by the HTTP/1.1
      // header parser).
      if ConnectionFacade.isHttp2PriorKnowledgePreface rawMethod path httpVersion then
        // HTTP/2 runs its own loop from here; the HTTP/1.x head deadline ends.
        this.disarmDeadline()
        let request =
          { httpVersion      = httpVersion
            binding          = runtime.matchedBinding
            rawPath          = path
            rawHost          = ""
            rawMethod        = rawMethod
            headers          = requestHeaders
            rawForm          = [||]
            rawQuery         = rawQuery
            files            = files
            multiPartFields  = multiPartFields }
        return Ok request
      else

      let! headersRes =
        if headersRead then ValueTask<Result<List<string*string>, Error>>(Ok requestHeaders)
        else reader.readHeadersInto(requestHeaders)
      // The head is complete (or failed): the body is not under its deadline.
      this.disarmDeadline()
      match headersRes with
      | Result.Error e -> return Result.Error e
      | Ok headers ->

      // Header names are stored lowercase. These lookups use the null-returning
      // variant because the probed headers are usually absent, and building the
      // Choice error message for each miss was a measurable per-request cost.
      let header name = tryGetFirstWithComparison StringComparison.Ordinal headers name
      match header "host" with
      | null ->
        return Result.Error (InputDataError (None, "Missing 'Host' header"))
      | rawHost ->

      match RequestFraming.requestFraming httpVersion headers with
      | Result.Error e -> return Result.Error e
      | Ok framing ->

      let contentType = match header "content-type" with null -> absentContentType | v -> Choice1Of2 v
      match framing with
      | Length n when n > int64 runtime.maxContentLength ->
        // Refused before any `100 Continue`, so the client need not send the body.
        return Result.Error (InputDataError (Some 413, "Payload too large"))
      | Chunked when not Globals.readRequestBodiesOnDemand
                     && (match contentType with Choice1Of2 ce -> String.startsWith "multipart/form-data" ce | _ -> false) ->
        // The multipart parser reads straight from the connection and needs
        // the body's length to stay within it.
        return Result.Error (InputDataError (Some 411, "Length Required"))
      | _ ->

      // With `Globals.readRequestBodiesOnDemand` the body stays on the
      // connection for `RequestBody` (and `100 Continue` waits for it). An
      // h2c upgrade request keeps its body: HTTP/2 serves it from `rawForm`.
      match framing with
      | Length _ | Chunked when Globals.readRequestBodiesOnDemand && isNull (header "upgrade") ->
        bodyFraming <- framing
        bodyContentType <- contentType
        bodyExpectsContinue <-
          (match header "expect" with
           | null -> false
           | expect -> String.equalsOrdinalCI (expect.Trim()) "100-continue")
        bodyRemaining <- (match framing with Length n -> n | _ -> 0L)
        bodyState <- Unread
        return Ok (this.buildRequest httpVersion path rawHost rawMethod rawQuery)
      | _ ->

      // 100-continue handling (the expectation token is case-insensitive)
      match framing, header "expect" with
      | NoBody, _ | _, null -> ()
      | _, expect when String.equalsOrdinalCI (expect.Trim()) "100-continue" ->
        let! _ = httpOutput.run HttpRequest.empty Intermediate.CONTINUE
        ()
      | _ -> ()

      match framing with
      | NoBody -> ()
      | _ -> this.armBodyDeadline()
      let! postRes =
        match framing with
        | NoBody ->
          Task.FromResult(Ok ())
        | Length n ->
          this.parsePostData runtime.maxContentLength (Choice1Of2 (string n)) contentType
          |> fun op -> op.AsTask()
        | Chunked ->
          task {
            match! readChunkedBody runtime.maxContentLength with
            | Ok body ->
              _rawForm <- body
              return Ok ()
            | Result.Error e ->
              return Result.Error e
          }
      this.disarmDeadline()
      match postRes with
      | Result.Error e -> return Result.Error e
      | Ok () ->

      return Ok (this.buildRequest httpVersion path rawHost rawMethod rawQuery)
    }

  member private this.buildRequest httpVersion path rawHost rawMethod rawQuery =
    { httpVersion      = httpVersion
      binding          = runtime.matchedBinding
      rawPath          = path
      rawHost          = rawHost
      rawMethod        = rawMethod
      headers          = requestHeaders
      rawForm          = _rawForm
      rawQuery         = rawQuery
      files            = files
      multiPartFields  = multiPartFields }

  /// Deletes the upload temp files of the current request. Called once its
  /// response has been written, and again when the connection ends, so a web
  /// part that wants to keep an upload must move or copy it while it handles
  /// the request (streaming it back with `Files.sendFile` is fine: the response
  /// is complete before the file is removed). Never throws.
  member private this.deleteTempFiles () =
    if tempFiles.Count > 0 then
      for path in tempFiles do
        try File.Delete path with _ -> ()
      tempFiles.Clear()

  /// Clear pooled per-connection collections at the start of every request rather than
  /// allocating fresh ones. The collections live on the ConnectionFacade and are reset
  /// here, before the new request is parsed in.
  member private this.resetRequest () =
    this.deleteTempFiles()
    requestHeaders.Clear()
    files.Clear()
    multiPartFields.Clear()
    _rawForm <- [||]
    bodyState <- NoPendingBody
    bodyFraming <- NoBody
    bodyExpectsContinue <- false

  /// Finish a request from a buffered head: synchronously for a request without a body
  /// or `Expect` header, otherwise on the streaming path, which behaves as before.
  member private this.requestFromHead (head : BufferedHead) : SocketOp<HttpRequest> =
    match head with
    | HeadParsed (struct (rawMethod, path, rawQuery, httpVersion)) ->
      this.disarmDeadline()
      let header name = tryGetFirstWithComparison StringComparison.Ordinal requestHeaders name
      match header "host" with
      | null ->
        ValueTask<Result<HttpRequest,Error>>(Result.Error (InputDataError (None, "Missing 'Host' header")))
      | rawHost ->
        if isNull (header "expect") && isNull (header "content-length") && isNull (header "transfer-encoding") then
          ValueTask<Result<HttpRequest,Error>>(Ok (this.buildRequest httpVersion path rawHost rawMethod rawQuery))
        else
          ValueTask<Result<HttpRequest,Error>>(
            this.readRequestAsync (ValueSome (rawMethod, path, rawQuery, httpVersion)) true)
    | HeadFailed e ->
      this.disarmDeadline()
      ValueTask<Result<HttpRequest,Error>>(Result.Error e)
    | HeadStreaming
    | HeadIncomplete ->
      // The streaming parser waits for the rest of the head: keep it under the
      // head deadline (`readRequestAsync` disarms it once the head is read).
      if Volatile.Read(&headDeadline) = 0L || waitingIdle then
        this.armDeadline Globals.requestHeadTimeout false
      ValueTask<Result<HttpRequest,Error>>(this.readRequestAsync ValueNone false)

  // -------------------------------------------------------------------------
  // Bodies read on demand (`Globals.readRequestBodiesOnDemand`)
  // -------------------------------------------------------------------------

  /// Send `100 Continue` if the client waits for it. Written straight to the
  /// transport: the web part is running, so `httpOutput`'s context is in use.
  member private this.continueIfExpected () : Task<unit> =
    if not bodyExpectsContinue then Task.FromResult(())
    else
      bodyExpectsContinue <- false
      task {
        let bytes = Globals.UTF8.GetBytes "HTTP/1.1 100 Continue\r\n\r\n"
        let! _ = connection.transport.write(Memory<byte>(bytes)).AsTask()
        let! _ = connection.transport.flush().AsTask()
        ()
      }

  /// Start reading a deferred body: `100 Continue`, then the body deadline.
  member private this.startBody () : Task<unit> =
    task {
      bodyState <- Streaming
      do! this.continueIfExpected ()
      this.armBodyDeadline()
    }

  member private this.endBody (ok : bool) =
    this.disarmDeadline()
    bodyState <- if ok then BodyRead else BodyBroken

  /// `RequestBody.read`: the whole body, read as before the web parts.
  member private this.readPendingBody () : Task<Result<byte[], Error>> =
    task {
      do! this.startBody ()
      let! result =
        match bodyFraming with
        | Length n ->
          task {
            match! (this.parsePostData runtime.maxContentLength (Choice1Of2 (string n)) bodyContentType).AsTask() with
            | Ok () -> return Ok _rawForm
            | Result.Error e -> return Result.Error e
          }
        | Chunked ->
          task {
            match! readChunkedBody runtime.maxContentLength with
            | Ok body ->
              match bodyContentType with
              | Choice1Of2 ce when String.startsWith "multipart/form-data" ce ->
                // The streaming multipart parser needs the body's length, so
                // a chunked one is parsed once it is all here.
                match (try MultipartBody.parse runtime ce body files multiPartFields tempFiles with ex -> Result.Error ex.Message) with
                | Ok () -> return Ok [||]
                | Result.Error message -> return Result.Error (InputDataError (Some 400, "Bad Request: " + message))
              | _ ->
                _rawForm <- body
                return Ok body
            | Result.Error e -> return Result.Error e
          }
        | NoBody -> Task.FromResult(Ok [||])
      this.endBody (Result.isOk result)
      return result
    }

  /// `RequestBody.tryStream`: the body's bytes, read as the stream is.
  member private this.openPendingBody () : Stream * int64 option =
    bodyState <- Streaming
    let mutable started = false
    let fail (message : string) =
      this.endBody false
      raise (IOException message)
    match bodyFraming with
    | Length n ->
      let readSome (buffer : byte[]) (offset : int) (count : int) : Task<int> =
        task {
          if not started then
            started <- true
            do! this.startBody ()
          if bodyRemaining = 0L || count = 0 then return 0
          else
            let n = int (min (int64 count) bodyRemaining)
            let mutable got = 0
            do! reader.readPostData n (fun mem c ->
                  mem.Span.Slice(0, c).CopyTo(Span<byte>(buffer, offset + got, c))
                  got <- got + c)
            if got < n then return fail "The client closed the connection before sending the whole request body"
            else
              bodyRemaining <- bodyRemaining - int64 got
              if bodyRemaining = 0L then this.endBody true
              return got
        }
      (new ReadOnlyFuncStream(readSome) :> Stream), Some n
    | _ ->
      // Chunked (RFC 9112 §7.1): chunk sizes, data and the trailer section
      // are read as the stream is; the data is at most `maxContentLength`.
      let mutable chunkLeft = 0L
      let mutable total = 0L
      let mutable finished = false
      let readSome (buffer : byte[]) (offset : int) (count : int) : Task<int> =
        task {
          if not started then
            started <- true
            do! this.startBody ()
          if chunkLeft = 0L && not finished then
            match! reader.readLine() with
            | Result.Error _ -> fail "The client closed the connection in the middle of the request body"
            | Ok line ->
              match RequestFraming.tryParseChunkSize line with
              | ValueNone -> fail "Invalid chunk size in the request body"
              | ValueSome 0L ->
                match! reader.readHeadersInto (List<string*string>()) with
                | Result.Error _ -> fail "Invalid trailer section in the request body"
                | Ok _ ->
                  finished <- true
                  this.endBody true
              | ValueSome size when total + size > int64 runtime.maxContentLength ->
                fail "The request body is larger than maxContentLength"
              | ValueSome size -> chunkLeft <- size
          if finished || count = 0 then return 0
          else
            let n = int (min (int64 count) chunkLeft)
            let mutable got = 0
            do! reader.readPostData n (fun mem c ->
                  mem.Span.Slice(0, c).CopyTo(Span<byte>(buffer, offset + got, c))
                  got <- got + c)
            if got < n then return fail "The client closed the connection in the middle of the request body"
            else
              chunkLeft <- chunkLeft - int64 got
              total <- total + int64 got
              if chunkLeft = 0L then
                match! reader.readLine() with
                | Ok "" -> ()
                | _ -> fail "Invalid chunk in the request body"
              return got
        }
      (new ReadOnlyFuncStream(readSome) :> Stream), None

  /// The deferred body for `RequestBody`, or null when there is none.
  member private this.pendingBody () : RequestBody.IPendingBody =
    if bodyState <> Unread then Unchecked.defaultof<_>
    else
      { new RequestBody.IPendingBody with
          member _.IsPending = bodyState = Unread
          member _.ReadAll () = this.readPendingBody ()
          member _.OpenStream () = this.openPendingBody ()
          member _.ClosesConnection = not (this.unreadBodyCanBeSkipped ()) }

  /// Whether `finishPendingBody` will try to skip what is left of the body
  /// rather than close the connection.
  member private this.unreadBodyCanBeSkipped () =
    match bodyState with
    | NoPendingBody | BodyRead -> true
    | BodyBroken -> false
    | Unread | Streaming when bodyExpectsContinue -> false
    | Unread | Streaming ->
      match bodyFraming with
      | Length _ -> bodyRemaining <= Globals.maxUnreadRequestBodyBytes
      | Chunked -> bodyState = Unread
      | NoBody -> true

  /// After the response: true when the connection can carry another request.
  /// A body no web part read (or read only in part) is skipped when what is
  /// left is at most `Globals.maxUnreadRequestBodyBytes`; otherwise, or when
  /// the client still waits for `100 Continue` and may never send it, the
  /// connection is closed.
  member private this.finishPendingBody () : Task<bool> =
    task {
      match bodyState with
      | NoPendingBody | BodyRead -> return true
      | BodyBroken -> return false
      | Unread | Streaming when bodyExpectsContinue -> return false
      | Unread | Streaming ->
        match bodyFraming with
        | Length _ when bodyRemaining <= Globals.maxUnreadRequestBodyBytes ->
          this.armBodyDeadline()
          let! skipped = (reader.skip (int bodyRemaining)).AsTask()
          this.disarmDeadline()
          return Result.isOk skipped
        | Chunked when bodyState = Unread ->
          this.armBodyDeadline()
          let! drained = readChunkedBody (int (min Globals.maxUnreadRequestBodyBytes (int64 Int32.MaxValue)))
          this.disarmDeadline()
          return Result.isOk drained
        | _ -> return false
    }

  member this.readRequest () : SocketOp<HttpRequest> =
    this.resetRequest()
    this.requestFromHead (reader.tryReadRequestHead requestHeaders)

  member this.exitHttpLoopWithError (err:Error) = task{
      lingerOnClose <- (match err with InputDataError _ -> true | _ -> false)
      // The connection closes after this answer: a request that asked to
      // close makes the response say so (RFC 9112 §9.6).
      let closing = { HttpRequest.empty with headers = List<string*string>([ "connection", "close" ]) }
      match err with
      | InputDataError (None, msg) ->
        let! _ = httpOutput.run closing (RequestErrors.BAD_REQUEST msg)
        ()

      | InputDataError (Some status,msg) ->
        match Http.HttpCode.tryParse status with 
        | (Choice1Of2 statusCode) ->
          let! _ = httpOutput.run closing (Response.response statusCode (Globals.UTF8.GetBytes msg))
          ()
        | (Choice2Of2 _err) when status = 431 ->
          // No HttpCode case for 431 (RFC 6585 §5).
          let tooLarge (ctx : HttpContext) =
            async.Return (Some { ctx with
                                   response =
                                     { ctx.response with
                                         status = { code = 431; reason = "Request Header Fields Too Large" }
                                         content = Bytes (Globals.UTF8.GetBytes msg) } })
          let! _ = httpOutput.run closing tooLarge
          ()
        | (Choice2Of2 _err) ->
          let! _ = httpOutput.run closing (RequestErrors.BAD_REQUEST msg)
          ()
      | _ -> ()
      return Ok(false)
    }

  /// Returns true if the parsed request line is the literal HTTP/2 connection
  /// preface ("PRI * HTTP/2.0") that begins a prior-knowledge HTTP/2 cleartext
  /// connection (RFC 7540 §3.4). This (method, target, version) triple is
  /// impossible in any conforming HTTP/1.1 request, making it a safe in-band
  /// discriminator for protocol selection.
  static member internal isHttp2PriorKnowledgePreface (rawMethod: string)
                                                      (path: string)
                                                      (httpVersion: string) : bool =
    rawMethod = "PRI" && path = "*" && httpVersion = "HTTP/2.0"

  /// Returns true if `request` carries an HTTP/1.1 → HTTP/2 cleartext (h2c)
  /// upgrade per RFC 7540 §3.2. The client must send all of:
  ///   * `Connection: Upgrade, HTTP2-Settings` (in any order; case-insensitive)
  ///   * `Upgrade: h2c`
  ///   * `HTTP2-Settings: <base64url-encoded SETTINGS payload>`
  /// The `HTTP2-Settings` value is not validated here — that is the
  /// upgrade handler's job — we only check for its presence.
  static member internal isH2cUpgradeRequest (request: HttpRequest) : bool =
    let isUpgradeH2c =
      match request.headerOrNull "upgrade" with
      | null -> false
      | v -> String.equalsOrdinalCI (v.Trim()) "h2c"
    let connectionMentionsUpgradeAndSettings =
      isUpgradeH2c &&
        (match request.header "connection" with
         | Choice1Of2 v ->
           let parts =
             v.Split([| ',' |], StringSplitOptions.RemoveEmptyEntries)
             |> Array.map (fun s -> s.Trim())
           let has token = parts |> Array.exists (fun p -> String.equalsOrdinalCI p token)
           has "upgrade" && has "HTTP2-Settings"
         | Choice2Of2 _ -> false)
    let hasSettingsHeader =
      connectionMentionsUpgradeAndSettings &&
        (match request.header "http2-settings" with
         | Choice1Of2 _ -> true
         | Choice2Of2 _ -> false)
    isUpgradeH2c && connectionMentionsUpgradeAndSettings && hasSettingsHeader

  /// `processRequest` without a Task per request: an ordinary HTTP/1.x request
  /// whose parsing, web part and response all complete synchronously completes
  /// synchronously. Everything else continues in `processRequestAsync`.
  member internal this.processRequestValue () : ValueTask<Result<bool, Error>> =
    this.processRequestFrom (this.readRequest())

  member private this.processRequestFrom (reqRes : SocketOp<HttpRequest>) : ValueTask<Result<bool, Error>> =
    if reqRes.IsCompletedSuccessfully then
      match reqRes.Result with
      | Ok request when
          not (ConnectionFacade.isHttp2PriorKnowledgePreface request.rawMethod request.rawPath request.httpVersion)
          && not (runtime.http2Enabled && ConnectionFacade.Http2UpgradeHandler.IsSome && ConnectionFacade.isH2cUpgradeRequest request) ->
        // runValue reports failures as an Error result rather than throwing.
        httpOutput.runValueWith request webpart (this.pendingBody())
      | _ ->
        ValueTask<Result<bool, Error>>(this.processRequestAsync reqRes)
    else
      ValueTask<Result<bool, Error>>(this.processRequestAsync reqRes)

  member this.processRequest () : Task<Result<bool, Error>> =
    this.processRequestValue().AsTask()

  member private this.processRequestAsync (request : SocketOp<HttpRequest>) : Task<Result<bool, Error>> =
    task {
      let! reqRes = request
      match reqRes with
      | Result.Error err ->
        // Couldn't parse HTTP request; answering with BAD_REQUEST and closing the connection.
        return! this.exitHttpLoopWithError err
      | Ok request ->
        // RFC 7540 §3.4: prior-knowledge HTTP/2 cleartext is signalled by
        // the connection opening with "PRI * HTTP/2.0\r\n…" — `readRequest`
        // tags such connections by returning a sentinel request with
        // method="PRI", path="*", version="HTTP/2.0". Hand it to the
        // prior-knowledge handler if one is registered. With no handler
        // present we fall through and the request will be rejected as a
        // missing-Host BAD_REQUEST further down — preserving the
        // pre-HTTP/2 behaviour for servers that haven't wired in HTTP/2.
        if ConnectionFacade.isHttp2PriorKnowledgePreface
             request.rawMethod request.rawPath request.httpVersion then
          match ConnectionFacade.Http2PriorKnowledgeHandler with
          | Some handler when runtime.http2Enabled ->
            try
              return! handler this
            with ex ->
              return Result.Error (Error.ConnectionError ex.Message)
          | _ ->
            return! this.exitHttpLoopWithError
              (InputDataError (Some 400, "HTTP/2 prior-knowledge not supported"))
        else
        // RFC 7540 §3.2: if the client requested an h2c upgrade and a handler
        // is registered, hand the connection over. The handler owns the
        // connection from here on (writes the 101, runs HTTP/2). If no handler
        // is registered the upgrade headers are simply ignored and the request
        // is processed as a normal HTTP/1.1 request — preserving backward
        // compatibility for servers that haven't wired in HTTP/2.
        //
        // The WebSocket Upgrade (`Upgrade: websocket`) is handled by user web
        // parts via the `handShake` combinator and is unaffected: we only
        // intercept requests whose `Upgrade` token is exactly `h2c`.
        match ConnectionFacade.Http2UpgradeHandler with
        | Some handler when runtime.http2Enabled && ConnectionFacade.isH2cUpgradeRequest request ->
          try
            return! handler this request
          with ex ->
            return Result.Error (Error.ConnectionError ex.Message)
        | _ ->
          try
            let! runRes = (httpOutput.runValueWith request webpart (this.pendingBody())).AsTask()
            match runRes with
            | Result.Error err -> return Result.Error err
            | Ok keepAlive -> return Ok keepAlive
          with ex ->
            return Result.Error (Error.ConnectionError ex.Message)
    }

  /// Arm the request-head deadline `timeout` from now (`idle`: waiting for the
  /// first byte of a request). A zero or infinite timeout disarms it.
  member private this.armDeadline (timeout : TimeSpan) (idle : bool) =
    if timeout > TimeSpan.Zero && timeout <> Timeout.InfiniteTimeSpan then
      waitingIdle <- idle
      Volatile.Write(&bodyBytesBase, -1L)
      Volatile.Write(&headDeadline, Environment.TickCount64 + int64 timeout.TotalMilliseconds)
    else
      this.disarmDeadline()

  /// Arm the request-body deadline: `Globals.requestBodyTimeout` from now,
  /// extended by the sweeper for every byte received from here on.
  member private this.armBodyDeadline () =
    this.armDeadline Globals.requestBodyTimeout false
    if Volatile.Read(&headDeadline) <> 0L then
      Volatile.Write(&bodyBytesBase, reader.bytesReceived)

  member internal this.disarmDeadline () =
    waitingIdle <- false
    if Volatile.Read(&headDeadline) <> 0L then
      lock deadlineLock (fun () ->
        headDeadline <- 0L
        bodyBytesBase <- -1L)

  /// The armed deadline, extended while a body is read by the time
  /// `Globals.minRequestBodyDataRate` allows for the bytes received; 0 when none.
  member private this.effectiveDeadline () =
    let deadline = Volatile.Read(&headDeadline)
    let bodyBase = Volatile.Read(&bodyBytesBase)
    let rate = Globals.minRequestBodyDataRate
    if deadline = 0L || bodyBase < 0L || rate <= 0 then deadline
    else deadline + (max 0L (reader.bytesReceived - bodyBase)) * 1000L / int64 rate

  /// Called by the pool's sweeper: shuts the connection down if its request-head
  /// or request-body deadline has passed `now` (an Environment.TickCount64 value).
  member internal this.expireDeadline (now : int64) =
    let deadline = this.effectiveDeadline()
    if deadline <> 0L && deadline <= now then
      lock deadlineLock (fun () ->
        let deadline = this.effectiveDeadline()
        if deadline <> 0L && deadline <= now then
          headDeadline <- 0L
          bodyBytesBase <- -1L
          this.shutdown())

  member this.shutdown() =
      reader.cancelPendingReads()
      // Shutdown transport FIRST to unblock any waiting reads in readLoop
      // This prevents the readLoop from being stuck in transport.read() when we set running=false
      connection.transport.shutdown()
      reader.stop()

  /// Close our side of the connection, which ends the response, then read and
  /// discard what the client still sends until it closes too, for at most
  /// `Globals.lingeringCloseTimeout`. Closing a socket that still receives
  /// data resets the connection, and the client may lose the response.
  /// Shutting the connection down (the server stopping) ends it early.
  member private this.lingeringClose () : Task<unit> =
    task {
      let timeout = Globals.lingeringCloseTimeout
      if timeout > TimeSpan.Zero then
        use limit = new CancellationTokenSource(timeout)
        let buffer = Globals.BufferPool.rent 8192
        try
          try
            let socket =
              match connection.transport with
              | :? TcpTransport as tcp -> Volatile.Read(&tcp.acceptSocket)
              | :? SslTransport as ssl -> Volatile.Read(&ssl.acceptSocket)
              | _ -> null
            if not (isNull socket) then
              do! this.closeNotify limit.Token
              socket.Shutdown(System.Net.Sockets.SocketShutdown.Send)
              // Read from the socket, under TLS too: what arrives is
              // discarded, so it need not be decrypted.
              let mutable left = 64L * 1024L * 1024L
              while left > 0L do
                let! n = socket.ReceiveAsync(Memory<byte>(buffer), System.Net.Sockets.SocketFlags.None, limit.Token)
                left <- if n = 0 then 0L else left - int64 n
          with _ -> () // The time is up, or the connection is gone.
        finally
          Globals.BufferPool.returnArray buffer true
    }

  /// Over TLS, send close_notify: the connection ends here, not because it
  /// was cut (RFC 8446 §6.1). Never throws.
  member private this.closeNotify (ct : CancellationToken) : Task<unit> =
    task {
      match connection.transport with
      | :? SslTransport as ssl ->
        match Volatile.Read(&ssl.sslStream) with
        | null -> ()
        | stream ->
          try do! stream.ShutdownAsync().WaitAsync(ct)
          with _ -> ()
      | _ -> ()
    }

  member private this.recycleConnection() =
      // Clear the line buffer to prevent data leakage and ensure clean state for reuse
      Array.Clear(connection.lineBuffer)
      connection.lineBufferCount <- 0
      try connection.pipe.Writer.Complete() with _ -> ()
      try connection.pipe.Reader.Complete() with _ -> ()
      try connection.pipe.Reset() with _ -> ()
      // Note: Push() now notifies the tracker that connection is being returned
      connectionPool.Push(this)

  // Return the lineBuffer to Suave's private BufferPool when the connection is disposed.
  interface IDisposable with
    member this.Dispose() =
      Suave.Globals.BufferPool.returnArray connection.lineBuffer true

  /// The request loop initialises a request with a processor to handle the
  /// incoming stream and possibly pass the request to the web parts, a protocol,
  /// a web part, an error handler and a Connection to use for read-write
  /// communication -- getting the initial request stream.
  member this.requestLoop () =
    task {
      let mutable flag = true
      let mutable result = Ok ()
      while flag && not (cancellationToken.IsCancellationRequested) do
        // Wait for the next request head here, in the loop whose state machine is
        // allocated once per connection, rather than deep inside the parser where
        // every nested task would suspend and allocate a state machine per request.
        // A read failure ends the loop quietly, as it did when raised by the parser.
        // The head is then taken with a single pipe read (see `tryReadRequestHead`).
        this.resetRequest()
        try
          pendingHead <- reader.tryReadRequestHead requestHeaders
          if pendingHead.IsHeadIncomplete then
            // Idle until the next request starts, then under the head deadline.
            this.armDeadline Globals.keepAliveTimeout true
          while flag && pendingHead.IsHeadIncomplete do
            let! received = reader.receive()
            match! reader.commitReceived received with
            | Ok () ->
              pendingHead <- reader.tryReadRequestHead requestHeaders
              if waitingIdle && pendingHead.IsHeadIncomplete then
                this.armDeadline Globals.requestHeadTimeout false
            | Result.Error _ -> flag <- false
        with _ ->
          flag <- false
        if flag then
          let head = pendingHead
          pendingHead <- HeadIncomplete
          let! b = this.processRequestFrom (this.requestFromHead head)
          match b with
          | Ok b when b && bodyState <> NoPendingBody ->
            let! reusable = this.finishPendingBody ()
            flag <- reusable
            lingerOnClose <- not reusable
          | Ok b ->
            flag <- b
            match bodyState with
            | Unread | Streaming | BodyBroken -> lingerOnClose <- true
            | NoPendingBody | BodyRead -> ()
          | Result.Error e ->
            flag <- false
            result <- Result.Error e
          this.deleteTempFiles()
      return result
    }

  member this.accept(binding) = task{
    let clientIp = (binding.ip.ToString())
    if Globals.verbose then
      Globals.writeMessage $"[Conn:{connectionId}] accept: {clientIp} connected. Now has {tracker.ActiveConnectionCount} connected"
    connection.socketBinding <- binding
    lingerOnClose <- false
    // Server shutdown ends a pending receive by shutting the connection down, so
    // transports need not pass the server token to every read.
    let shutdownOnCancel = cancellationToken.UnsafeRegister((fun state -> (state :?> ConnectionFacade).shutdown()), this)
    try
      try
        reader.init()
        let! loopRes = this.requestLoop()
        if lingerOnClose then
          this.disarmDeadline()
          do! this.lingeringClose ()
        elif not cancellationToken.IsCancellationRequested then
          use limit = new CancellationTokenSource(TimeSpan.FromSeconds 1.)
          do! this.closeNotify limit.Token
        match loopRes with
        | Ok () -> ()
        | Result.Error err ->
          if Globals.verbose then
            do Globals.writeMessage $"[Conn:{connectionId}] accept: Error: {err}"
      with ex ->
        if Globals.verbose then
          do Globals.writeMessage $"[Conn:{connectionId}] accept: Exception: {ex.Message}"
    finally
      shutdownOnCancel.Dispose()
      // Before the connection goes back to the pool: the sweeper must not shut
      // down the connection's next client for this client's deadline.
      this.disarmDeadline()
      this.deleteTempFiles()
      // The reader pumps the inbound transport on demand from inside the request
      // loop, so by the time requestLoop has returned there is no background
      // reader task to await \u2014 just shut the transport down and recycle.
      this.shutdown()

    this.recycleConnection()
    if Globals.verbose then
        do Globals.writeMessage $"[Conn:{connectionId}] accept:Disconnected {clientIp}. {tracker.ActiveConnectionCount} connected."
  }
