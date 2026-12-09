/// Run scripts in a FastCGI application, such as PHP-FPM: the role nginx's
/// `fastcgi_pass` plays. Each request opens a connection to the application,
/// sends the CGI variables (RFC 3875) and the request body, and streams the
/// application's response back to the client.
///
/// ```fsharp
/// let php = FastCgi.fastCgi (UnixDomainSocketEndPoint "/run/php/php8.3-fpm.sock") "/var/www/html"
/// startWebServer defaultConfig (choose [ php; Files.browse "/var/www/html" ])
/// ```
///
/// A request whose path names no script (see `FastCgiOptions.extensions`), or
/// a script that does not exist, is left to the next WebPart, so scripts and
/// static files can be served side by side.
module Suave.FastCgi

open System
open System.Collections.Generic
open System.IO
open System.Net
open System.Net.Sockets
open System.Text
open System.Threading
open System.Threading.Tasks
open Suave
open Suave.Sockets

/// How `fastCgiWith` runs requests. Start from `fastCgiOptions`.
type FastCgiOptions =
  { /// Where the FastCGI application listens: an `IPEndPoint` or `DnsEndPoint`
    /// for TCP, or a `UnixDomainSocketEndPoint`.
    endpoint : EndPoint
    /// The directory the scripts are in, as the FastCGI application sees it.
    /// Sent as DOCUMENT_ROOT, and SCRIPT_FILENAME is the script's path under it.
    documentRoot : string
    /// Run this script for every request (a front controller such as
    /// `/index.php`); the request's path then reaches it in REQUEST_URI. When
    /// None, the script is the request's path: its first segment ending in one
    /// of `extensions` (`/blog/index.php/2024/post` runs `/blog/index.php` with
    /// PATH_INFO `/2024/post`).
    script : string option
    /// Appended to a request path ending in `/` to find its script.
    index : string
    /// The file name endings that make a path segment a script. A request
    /// without one is left to the next WebPart. Matched case-sensitively, as
    /// PHP-FPM's `security.limit_extensions` is.
    extensions : string list
    /// Only run a script that exists under `documentRoot` on this machine, and
    /// leave other requests to the next WebPart. Turn it off when the FastCGI
    /// application runs elsewhere (another host or container) and sees files
    /// this server cannot; the application must then refuse what it should not
    /// run (PHP-FPM: keep `security.limit_extensions` and
    /// `cgi.fix_pathinfo=0`).
    checkScriptExists : bool
    /// How long to wait for the application's response headers before
    /// answering 504 Gateway Timeout. The body is then streamed without a time
    /// limit.
    timeout : TimeSpan
    /// CGI variables to send in addition to the standard ones, or in place of
    /// them when the name is the same (`"HTTPS", "on"` behind a TLS-terminating
    /// proxy).
    parameters : (string * string) list
    /// Called with what the application writes to its error stream (PHP
    /// warnings and notices). Log here.
    onStderr : HttpContext -> string -> unit
    /// Called when a request fails, before the 502, 503 or 504 is sent. Log here.
    onError : HttpContext -> exn -> unit }

/// Options for the FastCGI application at `endpoint`, whose scripts are under
/// `documentRoot`: PHP scripts (`.php`), `index.php` for directories, only
/// scripts that exist, a 60 second timeout, the application's error stream
/// and errors ignored.
let fastCgiOptions (endpoint : EndPoint) (documentRoot : string) =
  { endpoint = endpoint
    documentRoot = documentRoot
    script = None
    index = "index.php"
    extensions = [ ".php" ]
    checkScriptExists = true
    timeout = TimeSpan.FromSeconds 60.
    parameters = []
    onStderr = fun _ _ -> ()
    onError = fun _ _ -> () }

// ---------------------------------------------------------------------------
// The FastCGI protocol, version 1 (https://fastcgi-archives.github.io/FastCGI_Specification.html)
//
// Every message is a record: an 8-byte header (version, type, request id,
// content length, padding length, reserved) and up to 65535 bytes of content.
// A request is BEGIN_REQUEST, then PARAMS records carrying name-value pairs,
// then STDIN records carrying the body; each stream ends with an empty record.
// The application answers with STDOUT and STDERR records and ends the request
// with END_REQUEST. We send one request per connection (no FCGI_KEEP_CONN),
// so the application closes the connection when it is done.
// ---------------------------------------------------------------------------

module internal Protocol =

  let [<Literal>] Version = 1uy
  let [<Literal>] BeginRequest = 1uy
  let [<Literal>] EndRequest = 3uy
  let [<Literal>] Params = 4uy
  let [<Literal>] Stdin = 5uy
  let [<Literal>] Stdout = 6uy
  let [<Literal>] Stderr = 7uy
  let [<Literal>] Responder = 1uy
  /// END_REQUEST protocol status: the application cannot take the request
  /// (CANT_MPX_CONN, OVERLOADED).
  let [<Literal>] CantMultiplex = 1uy
  let [<Literal>] Overloaded = 2uy
  let [<Literal>] MaxContent = 65535
  let [<Literal>] RequestId = 1

  let header (recordType : byte) (length : int) =
    [| Version; recordType; byte (RequestId >>> 8); byte RequestId; byte (length >>> 8); byte length; 0uy; 0uy |]

  let writeRecordAsync (out : Stream) (recordType : byte) (buffer : byte[]) (offset : int) (count : int) (ct : CancellationToken) =
    task {
      do! out.WriteAsync(header recordType count, 0, 8, ct)
      if count > 0 then do! out.WriteAsync(buffer, offset, count, ct)
    }

  /// Write `data` as records of `recordType`, without the empty record that
  /// ends the stream.
  let writeBytesAsync (out : Stream) (recordType : byte) (data : byte[]) (ct : CancellationToken) =
    task {
      let mutable offset = 0
      while offset < data.Length do
        let n = min MaxContent (data.Length - offset)
        do! writeRecordAsync out recordType data offset n ct
        offset <- offset + n
    }

  /// Copy `source` as records of `recordType`, without the closing empty record.
  let writeStreamAsync (out : Stream) (recordType : byte) (source : Stream) (ct : CancellationToken) =
    task {
      let buffer = Array.zeroCreate 32768
      let mutable go = true
      while go do
        let! n = source.ReadAsync(buffer, 0, buffer.Length, ct)
        if n = 0 then go <- false
        else do! writeRecordAsync out recordType buffer 0 n ct
    }

  let beginRequestBody = [| 0uy; Responder; 0uy; 0uy; 0uy; 0uy; 0uy; 0uy |]

  let private writeLength (out : MemoryStream) (n : int) =
    if n < 128 then out.WriteByte(byte n)
    else
      out.WriteByte(byte ((n >>> 24) ||| 0x80))
      out.WriteByte(byte (n >>> 16))
      out.WriteByte(byte (n >>> 8))
      out.WriteByte(byte n)

  /// Name-value pairs, each length in 1 byte below 128 and 4 bytes otherwise.
  let encodeParams (parameters : seq<string * string>) =
    use out = new MemoryStream()
    for (name, value) in parameters do
      let n = Encoding.UTF8.GetBytes name
      let v = Encoding.UTF8.GetBytes value
      writeLength out n.Length
      writeLength out v.Length
      out.Write(n, 0, n.Length)
      out.Write(v, 0, v.Length)
    out.ToArray()

  let readExactAsync (source : Stream) (buffer : byte[]) (count : int) (ct : CancellationToken) =
    task {
      let mutable read = 0
      while read < count do
        let! n = source.ReadAsync(buffer, read, count - read, ct)
        if n = 0 then raise (EndOfStreamException "The FastCGI application closed the connection mid-record")
        read <- read + n
    }

  /// The next record as (type, content buffer, content length). The buffer
  /// also holds the padding.
  let readRecordAsync (source : Stream) (ct : CancellationToken) =
    task {
      let h = Array.zeroCreate 8
      do! readExactAsync source h 8 ct
      if h.[0] <> Version then
        raise (InvalidDataException(sprintf "Unsupported FastCGI record version %d" h.[0]))
      let length = (int h.[4] <<< 8) ||| int h.[5]
      let total = length + int h.[6]
      let content = Array.zeroCreate total
      if total > 0 then do! readExactAsync source content total ct
      return struct (h.[1], content, length)
    }

/// The application's STDOUT as a stream: STDERR records go to `onStderr`, and
/// the stream ends at END_REQUEST.
type internal StdoutStream(source : Stream, onStderr : string -> unit) =
  inherit Stream()
  let mutable front : byte[] = [||]
  let mutable frontOffset = 0
  let mutable pending : byte[] = [||]
  let mutable pendingOffset = 0
  let mutable pendingCount = 0
  let mutable ended = false
  let mutable protocolStatus = 0uy
  let mutable limit = -1L
  let mutable delivered = 0L

  /// The END_REQUEST protocol status, once the stream has ended.
  member _.ProtocolStatus = protocolStatus
  member _.Ended = ended

  /// Deliver at most `n` bytes, and fail if the application sends fewer: the
  /// response's Content-Length has promised them.
  member _.Limit
    with set (n : int64) =
      limit <- n
      delivered <- 0L

  /// Put bytes read too far back in front of the stream.
  member _.Unread(bytes : byte[]) =
    front <- bytes
    frontOffset <- 0

  override x.ReadAsync(buffer : byte[], offset : int, count : int, ct : CancellationToken) : Task<int> =
    task {
      let count = if limit >= 0L then int (min (int64 count) (limit - delivered)) else count
      if count <= 0 then return 0
      elif frontOffset < front.Length then
        let n = min count (front.Length - frontOffset)
        Buffer.BlockCopy(front, frontOffset, buffer, offset, n)
        frontOffset <- frontOffset + n
        delivered <- delivered + int64 n
        return n
      else
        while pendingCount = 0 && not ended do
          let! struct (recordType, content, length) = Protocol.readRecordAsync source ct
          match recordType with
          | Protocol.Stdout ->
            pending <- content
            pendingOffset <- 0
            pendingCount <- length
          | Protocol.Stderr ->
            if length > 0 then onStderr (Encoding.UTF8.GetString(content, 0, length))
          | Protocol.EndRequest ->
            ended <- true
            if length >= 5 then protocolStatus <- content.[4]
          | _ -> ()
        if pendingCount = 0 then
          if limit >= 0L && delivered < limit then
            raise (EndOfStreamException "The FastCGI application sent less than its Content-Length")
          return 0
        else
          let n = min count pendingCount
          Buffer.BlockCopy(pending, pendingOffset, buffer, offset, n)
          pendingOffset <- pendingOffset + n
          pendingCount <- pendingCount - n
          delivered <- delivered + int64 n
          return n
    }

  override x.Read(buffer : byte[], offset : int, count : int) =
    x.ReadAsync(buffer, offset, count, CancellationToken.None).GetAwaiter().GetResult()

  override _.CanRead = true
  override _.CanSeek = false
  override _.CanWrite = false
  override _.Length = raise (NotSupportedException())
  override _.Position with get () = raise (NotSupportedException()) and set _ = raise (NotSupportedException())
  override _.Flush() = ()
  override _.Seek(_, _) = raise (NotSupportedException())
  override _.SetLength _ = raise (NotSupportedException())
  override _.Write(_, _, _) = raise (NotSupportedException())

/// The most response header bytes accepted from the application.
let private maxResponseHeadBytes = 65536

/// Read the application's response headers: the bytes before the first empty
/// line. None when the application ends the request without one.
let private readHeadAsync (stdout : StdoutStream) (ct : CancellationToken) =
  task {
    let head = new MemoryStream()
    let buffer = Array.zeroCreate 4096
    let mutable result = None
    let mutable go = true
    while go do
      let! n = stdout.ReadAsync(buffer, 0, buffer.Length, ct)
      if n = 0 then go <- false
      else
        let scanFrom = max 0 (int head.Length - 3)
        head.Write(buffer, 0, n)
        let bytes = head.GetBuffer()
        let length = int head.Length
        // The head ends at an empty line: CRLF CRLF, or LF LF from
        // applications that end lines with LF only.
        let mutable i = scanFrom
        while go && i < length do
          if bytes.[i] = '\n'B then
            let endsHead, headEnd =
              if i + 1 < length && bytes.[i + 1] = '\n'B then true, i + 2
              elif i + 2 < length && bytes.[i + 1] = '\r'B && bytes.[i + 2] = '\n'B then true, i + 3
              else false, 0
            if endsHead then
              result <- Some (Encoding.UTF8.GetString(bytes, 0, i))
              stdout.Unread(bytes.[headEnd .. length - 1])
              go <- false
          i <- i + 1
        if go && length > maxResponseHeadBytes then
          raise (InvalidDataException "The FastCGI application's response headers are too large")
    return result
  }

let private isTokenChar (c : char) =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || "!#$%&'*+-.^_`|~".IndexOf c >= 0

let private comparer = StringComparer.OrdinalIgnoreCase

/// Response headers the module or Suave writes itself, or that only describe
/// the connection to the application.
let private droppedResponseHeaders =
  HashSet<string>([ "status"; "content-length"; "transfer-encoding"; "connection"; "keep-alive"; "te"; "trailer"
                    "upgrade"; "proxy-connection"; "date"; "server" ], comparer)

/// The CGI response headers (RFC 3875 §6.3) as (status, headers, content
/// length), or an error for a malformed head.
let private parseHead (head : string) =
  let lines = head.Split('\n') |> Array.map (fun l -> l.TrimEnd '\r')
  let parsed =
    lines |> Array.map (fun line ->
      match line.IndexOf ':' with
      | i when i > 0 && line.Substring(0, i) |> Seq.forall isTokenChar -> Some (line.Substring(0, i), line.Substring(i + 1).Trim())
      | _ -> None)
  if parsed |> Array.exists Option.isNone then Result.Error "malformed response header"
  else
    let headers = parsed |> Array.choose id |> List.ofArray
    let find name = headers |> List.tryFind (fun (n, _) -> comparer.Equals(n, name)) |> Option.map snd
    let status =
      match find "status" with
      | Some value ->
        let value = value.Trim()
        match Int32.TryParse(if value.Length >= 3 then value.Substring(0, 3) else value) with
        | true, code when code >= 100 && code <= 599 && (value.Length = 3 || value.[3] = ' ') ->
          let reason = if value.Length > 4 then value.Substring(4).Trim() else ""
          let reason =
            if reason <> "" then reason
            else match HttpCode.tryParse code with Choice1Of2 c -> c.reason | Choice2Of2 _ -> ""
          Ok { code = code; reason = reason }
        | _ -> Result.Error "malformed Status header"
      | None when (find "location").IsSome -> Ok { code = 302; reason = "Found" }
      | None -> Ok { code = 200; reason = "OK" }
    let contentLength =
      match find "content-length" with
      | Some v ->
        match Int64.TryParse v with
        | true, n when n >= 0L && v |> Seq.forall Char.IsAsciiDigit -> Ok (Some n)
        | _ -> Result.Error "malformed Content-Length header"
      | None -> Ok None
    match status, contentLength with
    | Ok s, Ok cl ->
      Ok (s, headers |> List.filter (fun (n, _) -> not (droppedResponseHeaders.Contains n)), cl)
    | Result.Error e, _ | _, Result.Error e -> Result.Error e

/// Where to find the script for a request, as (SCRIPT_NAME, PATH_INFO).
let private resolveScript (options : FastCgiOptions) (request : HttpRequest) =
  let path = request.path
  let safe =
    path.StartsWith '/'
    && path.IndexOfAny([| '\\'; '\000' |]) < 0
    && path.Split('/') |> Array.forall (fun s -> s <> "." && s <> "..")
  if not safe then None
  else
    let found =
      match options.script with
      | Some script -> Some (script, "")
      | None ->
        let path = if path.EndsWith '/' then path + options.index else path
        let segments = path.Split('/')
        let isScript (segment : string) =
          options.extensions |> List.exists (fun ext -> segment.Length > ext.Length && segment.EndsWith(ext, StringComparison.Ordinal))
        match segments |> Array.tryFindIndex isScript with
        | Some i ->
          let scriptName = String.Join("/", segments.[.. i])
          let pathInfo = if i + 1 < segments.Length then "/" + String.Join("/", segments.[i + 1 ..]) else ""
          Some (scriptName, pathInfo)
        | None -> None
    match found with
    | Some (scriptName, _) when options.checkScriptExists ->
      let root = Path.GetFullPath options.documentRoot |> fun r -> r.TrimEnd(Path.DirectorySeparatorChar) + string Path.DirectorySeparatorChar
      let full = Path.GetFullPath(Path.Combine(root, scriptName.TrimStart('/')))
      if full.StartsWith(root, StringComparison.Ordinal) && File.Exists full then found else None
    | _ -> found

/// A request header can become an HTTP_ variable only if its name is letters,
/// digits and dashes: `X_User` and `X-User` would both be HTTP_X_USER, so a
/// client could pass a header off as one a proxy in front had set.
let private isCgiSafeHeaderName (name : string) =
  name.Length > 0 && name |> Seq.forall (fun c -> Char.IsAsciiLetterOrDigit c || c = '-')

/// The body to send, as the CONTENT_TYPE to send with it and a list of pieces
/// (bytes, or a file to copy).
type private BodyPiece =
  | Data of byte[]
  | FileData of string

/// Suave parses a `multipart/form-data` body over HTTP/1.1 before any WebPart
/// runs, keeping only its fields and files. Build an equivalent body from
/// them: the fields, then the files, under a fresh boundary.
let private multipartBody (request : HttpRequest) =
  let boundary = "SuaveFastCgi" + Guid.NewGuid().ToString("N")
  // As browsers do (HTML §4.10.21.8): quotes and line breaks in names are
  // percent-encoded.
  let escape (s : string) = s.Replace("\"", "%22").Replace("\r", "%0D").Replace("\n", "%0A")
  let utf8 (s : string) = Encoding.UTF8.GetBytes s
  let pieces =
    [ for (name, value) in request.multiPartFields do
        Data (utf8 (sprintf "--%s\r\nContent-Disposition: form-data; name=\"%s\"\r\n\r\n%s\r\n" boundary (escape name) value))
      for upload in request.files do
        // Files a custom `filePartSink` stored elsewhere cannot be sent.
        if IO.File.Exists upload.tempFilePath then
          Data (utf8 (sprintf "--%s\r\nContent-Disposition: form-data; name=\"%s\"; filename=\"%s\"\r\nContent-Type: %s\r\n\r\n"
                         boundary (escape upload.fieldName) (escape upload.fileName) upload.mimeType))
          FileData upload.tempFilePath
          Data (utf8 "\r\n")
      Data (utf8 (sprintf "--%s--\r\n" boundary)) ]
  "multipart/form-data; boundary=" + boundary, pieces

let private requestBody (request : HttpRequest) =
  let contentType = request.headers |> List.ofSeq |> List.tryFind (fun (n, _) -> comparer.Equals(n, "content-type")) |> Option.map snd
  match contentType with
  | Some ct when ct.StartsWith("multipart/form-data", StringComparison.OrdinalIgnoreCase)
                 && request.rawForm.Length = 0
                 && (request.files.Count > 0 || request.multiPartFields.Count > 0) ->
    let ct, pieces = multipartBody request
    Some ct, pieces
  | ct ->
    ct, (if request.rawForm.Length > 0 then [ Data request.rawForm ] else [])

let private bodyLength pieces =
  pieces |> List.sumBy (function Data b -> int64 b.Length | FileData f -> FileInfo(f).Length)

/// The CGI variables for a request (RFC 3875 §4.1), then the HTTP_ variables
/// for its headers, then `options.parameters`.
let private cgiParams (options : FastCgiOptions) (ctx : HttpContext) (scriptName : string, pathInfo : string) (contentType : string option) (contentLength : int64) =
  let request = ctx.request
  let root = options.documentRoot.TrimEnd('/')
  let secure = request.binding.scheme.secure
  let requestUri = if String.IsNullOrEmpty request.rawQuery then request.rawPath else request.rawPath + "?" + request.rawQuery
  let standard =
    [ "GATEWAY_INTERFACE", "CGI/1.1"
      "SERVER_SOFTWARE", "Suave"
      "SERVER_PROTOCOL", request.httpVersion
      "REQUEST_METHOD", request.rawMethod
      "REQUEST_SCHEME", (if secure then "https" else "http")
      "REQUEST_URI", requestUri
      "DOCUMENT_URI", request.path
      "QUERY_STRING", request.rawQuery
      "DOCUMENT_ROOT", root
      "SCRIPT_NAME", scriptName
      "SCRIPT_FILENAME", root + scriptName
      "SERVER_NAME", request.host
      "SERVER_ADDR", string request.binding.socketBinding.ip
      "SERVER_PORT", string request.binding.socketBinding.port
      "REMOTE_ADDR", string ctx.connection.ipAddr
      "REMOTE_PORT", string ctx.connection.port
      if secure then "HTTPS", "on"
      if pathInfo <> "" then
        "PATH_INFO", pathInfo
        "PATH_TRANSLATED", root + pathInfo
      match contentType with
      | Some ct -> "CONTENT_TYPE", ct
      | None -> ()
      if contentLength > 0L || contentType.IsSome then "CONTENT_LENGTH", string contentLength ]
  // Repeated headers are joined into one variable, as nginx does. `Proxy` is
  // dropped: as HTTP_PROXY it would set the outgoing proxy of many HTTP
  // clients (httpoxy, CVE-2016-5385).
  let headers = List<string>()
  let values = Dictionary<string, string>(StringComparer.Ordinal)
  for (name, value) in request.headers do
    if isCgiSafeHeaderName name
       && not (comparer.Equals(name, "content-type") || comparer.Equals(name, "content-length") || comparer.Equals(name, "proxy")) then
      let key = "HTTP_" + name.ToUpperInvariant().Replace('-', '_')
      match values.TryGetValue key with
      | true, existing ->
        values.[key] <- existing + (if comparer.Equals(name, "cookie") then "; " else ", ") + value
      | _ ->
        values.[key] <- value
        headers.Add key
  let fromHeaders = [ for key in headers -> key, values.[key] ]
  let overridden = HashSet<string>(options.parameters |> Seq.map fst, StringComparer.Ordinal)
  (standard @ fromHeaders |> List.filter (fun (n, _) -> not (overridden.Contains n))) @ options.parameters

let private connectAsync (endpoint : EndPoint) (ct : CancellationToken) =
  task {
    let socket =
      match endpoint with
      | :? UnixDomainSocketEndPoint -> new Socket(AddressFamily.Unix, SocketType.Stream, ProtocolType.Unspecified)
      | :? IPEndPoint as ip -> new Socket(ip.AddressFamily, SocketType.Stream, ProtocolType.Tcp)
      | _ -> new Socket(SocketType.Stream, ProtocolType.Tcp)
    let mutable connected = false
    try
      do! socket.ConnectAsync(endpoint, ct)
      if socket.ProtocolType = ProtocolType.Tcp then socket.NoDelay <- true
      connected <- true
      return socket
    finally
      if not connected then socket.Dispose()
  }

let private failWith (status : HttpCode) (message : string) (ctx : HttpContext) =
  Response.response status (Encoding.UTF8.GetBytes message) ctx

let private run (options : FastCgiOptions) (ctx : HttpContext) (target : string * string) (ct : CancellationToken) =
  task {
    use timeout = new CancellationTokenSource(options.timeout)
    use linked = CancellationTokenSource.CreateLinkedTokenSource(timeout.Token, ct)
    let mutable socket : Socket = null
    try
      try
        let contentType, pieces = requestBody ctx.request
        let parameters = cgiParams options ctx target contentType (bodyLength pieces)
        let! connected = connectAsync options.endpoint linked.Token
        socket <- connected
        let stream = new NetworkStream(socket, false)
        let out = new BufferedStream(stream, 65536)
        do! Protocol.writeRecordAsync out Protocol.BeginRequest Protocol.beginRequestBody 0 8 linked.Token
        do! Protocol.writeBytesAsync out Protocol.Params (Protocol.encodeParams parameters) linked.Token
        do! Protocol.writeRecordAsync out Protocol.Params [||] 0 0 linked.Token
        for piece in pieces do
          match piece with
          | Data b -> do! Protocol.writeBytesAsync out Protocol.Stdin b linked.Token
          | FileData path ->
            use file = IO.File.OpenRead path
            do! Protocol.writeStreamAsync out Protocol.Stdin file linked.Token
        do! Protocol.writeRecordAsync out Protocol.Stdin [||] 0 0 linked.Token
        do! out.FlushAsync(linked.Token)

        let stdout = new StdoutStream(stream, options.onStderr ctx)
        let! head = readHeadAsync stdout linked.Token
        match head with
        | None when stdout.ProtocolStatus = Protocol.Overloaded || stdout.ProtocolStatus = Protocol.CantMultiplex ->
          return! failWith HTTP_503 "The FastCGI application is overloaded." ctx
        | None ->
          raise (InvalidDataException "The FastCGI application ended the request without response headers")
          return None
        | Some head ->
        match parseHead head with
        | Result.Error e ->
          raise (InvalidDataException(sprintf "The FastCGI application sent a %s" e))
          return None
        | Ok (status, headers, contentLength) ->
          let bodyless = ctx.request.``method`` = HttpMethod.HEAD || status.code = 204 || status.code = 304 || status.code < 200
          let chunked = contentLength.IsNone && not bodyless
          contentLength |> Option.iter (fun n -> stdout.Limit <- n)
          // The connection now belongs to the response, which closes it.
          let owned = socket
          socket <- null
          let content =
            SocketTask
              (fun (conn, _) -> task {
                  use _ = owned
                  match contentLength with
                  | Some n -> do! conn.asyncWriteLn $"Content-Length: {n}"
                  | None when chunked -> do! conn.asyncWriteLn "Transfer-Encoding: chunked"
                  | None -> ()
                  do! conn.asyncWriteLn ""
                  do! conn.flush()
                  if not bodyless then
                    if chunked then do! transferStreamChunked conn stdout
                    else do! transferStream conn stdout
               })
          return Some { ctx with response = { ctx.response with status = status; headers = headers; content = content } }
      with ex ->
        options.onError ctx ex
        if timeout.IsCancellationRequested then
          return! failWith HTTP_504 "The FastCGI application did not answer in time." ctx
        else
          return! failWith HTTP_502 "Unable to run the request in the FastCGI application." ctx
    finally
      if not (isNull socket) then socket.Dispose()
  }

/// Runs requests in the FastCGI application `options` describes. A request
/// whose path names no script, or whose script does not exist (with
/// `checkScriptExists`), is left to the next WebPart. Answers 502 when the
/// application cannot be reached or sends a malformed response, 503 when it
/// reports being overloaded, and 504 when it does not answer within
/// `options.timeout`. Throws `ArgumentException` immediately for invalid
/// options.
///
/// Over HTTP/1.1 Suave parses `multipart/form-data` bodies before any WebPart
/// runs, so such a body is rebuilt from `request.multiPartFields` and
/// `request.files` (fields first, then files); files a custom `filePartSink`
/// stored elsewhere are left out.
let fastCgiWith (options : FastCgiOptions) : WebPart =
  if isNull options.endpoint then invalidArg (nameof options) "The endpoint is required"
  if String.IsNullOrWhiteSpace options.documentRoot then invalidArg (nameof options) "The document root is required"
  if options.timeout <= TimeSpan.Zero then invalidArg (nameof options) "The timeout must be positive"
  match options.script with
  | Some s when not (s.StartsWith '/') -> invalidArg (nameof options) "The script must be a path starting with /"
  | None when options.extensions |> List.forall String.IsNullOrEmpty -> invalidArg (nameof options) "At least one script extension is required"
  | _ -> ()
  fun ctx ->
    match resolveScript options ctx.request with
    | None -> async.Return None
    | Some target ->
      async {
        let! ct = Async.CancellationToken
        return! Async.AwaitTask (run options ctx target ct)
      }

/// Runs requests in the FastCGI application at `endpoint`, whose scripts are
/// under `documentRoot`, with `fastCgiOptions`. See `fastCgiWith`.
let fastCgi (endpoint : EndPoint) (documentRoot : string) : WebPart =
  fastCgiWith (fastCgiOptions endpoint documentRoot)