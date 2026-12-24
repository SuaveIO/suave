module Suave.Tests.RequestBody

open System
open System.IO
open System.Net
open System.Net.Http
open System.Net.Sockets
open System.Text
open System.Threading

open Expecto

open Suave
open Suave.Operators
open Suave.Successful
open Suave.Testing

let private freePort () =
  let l = new TcpListener(IPAddress.Loopback, 0)
  l.Start()
  let port = (l.LocalEndpoint :?> IPEndPoint).Port
  l.Stop()
  port

/// Run `app` with `Globals.readRequestBodiesOnDemand` (and the unread-body
/// limit) set, restoring both afterwards.
let private withOnDemand (maxUnread : int64) (app : WebPart) (body : int -> unit) =
  let saved = Globals.readRequestBodiesOnDemand, Globals.maxUnreadRequestBodyBytes
  Globals.readRequestBodiesOnDemand <- true
  Globals.maxUnreadRequestBodyBytes <- maxUnread
  let port = freePort ()
  let cfg = { defaultConfig with bindings = [ HttpBinding.createSimple HTTP "127.0.0.1" port ]; maxContentLength = 1000000 }
  let ctx = runWith cfg app
  try
    body port
  finally
    disposeContext ctx
    Globals.readRequestBodiesOnDemand <- fst saved
    Globals.maxUnreadRequestBodyBytes <- snd saved

/// Send `request` on a new connection and read until the server closes it
/// or `timeoutMs` passes without data.
let private exchange (port : int) (request : string) (timeoutMs : int) =
  use client = new TcpClient()
  client.Connect(IPAddress.Loopback, port)
  let s = client.GetStream()
  s.ReadTimeout <- timeoutMs
  let bytes = Encoding.ASCII.GetBytes request
  s.Write(bytes, 0, bytes.Length)
  use received = new MemoryStream()
  let buffer = Array.zeroCreate 8192
  let mutable go = true
  while go do
    let n = try s.Read(buffer, 0, buffer.Length) with _ -> 0
    if n <= 0 then go <- false else received.Write(buffer, 0, n)
  Encoding.ASCII.GetString(received.ToArray())

let private count (text : string) (part : string) =
  let mutable n = 0
  let mutable i = text.IndexOf part
  while i >= 0 do
    n <- n + 1
    i <- text.IndexOf(part, i + part.Length)
  n

/// Answers with what the request looked like before and after `RequestBody.read`.
let private beforeAndAfterRead : WebPart =
  fun ctx ->
    let before = sprintf "%b:%d" (RequestBody.isPending ctx) ctx.request.rawForm.Length
    (RequestBody.read (fun ctx ->
      OK (sprintf "%s|%b:%s" before (RequestBody.isPending ctx) (Encoding.UTF8.GetString ctx.request.rawForm)) ctx)) ctx

/// Answers with the body read through `RequestBody.tryStream`.
let private streamed : WebPart =
  fun ctx ->
    match RequestBody.tryStream ctx with
    | Some body ->
      async {
        use reader = new StreamReader(body.stream)
        let! text = reader.ReadToEndAsync() |> Async.AwaitTask
        return! OK (sprintf "%A:%s" body.length text) ctx
      }
    | None -> OK "no pending body" ctx

[<Tests>]
let requestBodyTests (_ : SuaveConfig) =
  testSequenced <| testList "RequestBody on demand" [
    testCase "the body is left for the web parts, and RequestBody.read reads it" <| fun _ ->
      withOnDemand 65536L beforeAndAfterRead (fun port ->
        use client = new HttpClient()
        use content = new StringContent("hello")
        let text = client.PostAsync(sprintf "http://127.0.0.1:%d/" port, content).Result.Content.ReadAsStringAsync().Result
        Expect.equal text "true:0|false:hello" "pending before, read after")

    testCase "a multipart body read on demand fills files and fields" <| fun _ ->
      let app =
        RequestBody.read <| fun ctx ->
          let fields = ctx.request.multiPartFields |> Seq.map (fun (k, v) -> k + "=" + v) |> String.concat ","
          let files = ctx.request.files |> Seq.map (fun f -> f.fileName + ":" + File.ReadAllText f.tempFilePath) |> String.concat ","
          OK (fields + "|" + files) ctx
      withOnDemand 65536L app (fun port ->
        use client = new HttpClient()
        use form = new MultipartFormDataContent()
        form.Add(new StringContent("hello"), "title")
        let file = new ByteArrayContent(Encoding.ASCII.GetBytes "file-content")
        file.Headers.ContentType <- Headers.MediaTypeHeaderValue "text/plain"
        form.Add(file, "upload", "a.txt")
        let text = client.PostAsync(sprintf "http://127.0.0.1:%d/" port, form).Result.Content.ReadAsStringAsync().Result
        Expect.equal text "title=hello|a.txt:file-content" "parsed on demand")

    testCase "a chunked multipart body, refused by default, is read on demand" <| fun _ ->
      let app =
        RequestBody.read <| fun ctx ->
          let fields = ctx.request.multiPartFields |> Seq.map (fun (k, v) -> k + "=" + v) |> String.concat ","
          OK fields ctx
      withOnDemand 65536L app (fun port ->
        use client = new HttpClient()
        use form = new MultipartFormDataContent()
        form.Add(new StringContent("hello"), "title")
        let bytes = form.ReadAsByteArrayAsync().Result
        use content = new ByteArrayContent(bytes)
        content.Headers.ContentType <- form.Headers.ContentType
        use request = new HttpRequestMessage(HttpMethod.Post, sprintf "http://127.0.0.1:%d/" port, Content = content)
        request.Headers.TransferEncodingChunked <- Nullable true
        let response = client.SendAsync(request).Result
        Expect.equal (response.Content.ReadAsStringAsync().Result) "title=hello" "parsed")

    testCase "RequestBody.tryStream streams Content-Length and chunked bodies" <| fun _ ->
      withOnDemand 65536L streamed (fun port ->
        let fixedLength = exchange port "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\nConnection: close\r\n\r\nhello" 5000
        Expect.stringContains fixedLength "Some 5L:hello" "Content-Length body"
        let chunked = exchange port "POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nConnection: close\r\n\r\n5\r\nhello\r\n6\r\n world\r\n0\r\n\r\n" 5000
        Expect.stringContains chunked "None:hello world" "chunked body")

    testCase "an unread body is skipped and the connection serves the next request" <| fun _ ->
      withOnDemand 65536L (OK "ok") (fun port ->
        let text =
          exchange port
            ("POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 3\r\n\r\nabc"
             + "POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n"
             + "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n") 5000
        Expect.equal (count text "HTTP/1.1 200") 3 "three responses on one connection"
        Expect.equal (count text "Connection: close") 1 "only the last response, whose request asked, closes")

    testCase "an unread body over the limit closes the connection after the response" <| fun _ ->
      withOnDemand 10L (OK "ok") (fun port ->
        let body = String('x', 100)
        let text =
          exchange port
            (sprintf "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 100\r\n\r\n%s" body
             + "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n") 5000
        Expect.equal (count text "HTTP/1.1 200") 1 "only the first request answered"
        Expect.stringContains text "Connection: close" "the response says the connection closes")

    testCase "100 Continue is sent only when the body is read" <| fun _ ->
      let app = choose [ Filters.path "/read" >=> beforeAndAfterRead; RequestErrors.UNAUTHORIZED "no" ]
      withOnDemand 65536L app (fun port ->
        let refused = exchange port "POST /refuse HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\nExpect: 100-continue\r\n\r\n" 5000
        Expect.isFalse (refused.Contains "100 Continue") "no 100 Continue for a body nobody reads"
        Expect.stringStarts refused "HTTP/1.1 401" "refused at once"
        use client = new TcpClient()
        client.Connect(IPAddress.Loopback, port)
        let s = client.GetStream()
        s.ReadTimeout <- 5000
        let send (text : string) = let b = Encoding.ASCII.GetBytes text in s.Write(b, 0, b.Length)
        send "POST /read HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\nExpect: 100-continue\r\nConnection: close\r\n\r\n"
        let buffer = Array.zeroCreate 4096
        let n = s.Read(buffer, 0, buffer.Length)
        Expect.stringStarts (Encoding.ASCII.GetString(buffer, 0, n)) "HTTP/1.1 100 Continue" "100 Continue when the body is read"
        send "hello"
        use reader = new StreamReader(s)
        Expect.stringContains (reader.ReadToEnd()) "true:0|false:hello" "then the body")

    testCase "a malformed body is answered with 400 when read, and the connection closed" <| fun _ ->
      withOnDemand 65536L beforeAndAfterRead (fun port ->
        let text =
          exchange port
            ("POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\nzz\r\n"
             + "GET / HTTP/1.1\r\nHost: x\r\n\r\n") 5000
        Expect.stringStarts text "HTTP/1.1 400" "400"
        Expect.equal (count text "HTTP/1.1 ") 1 "the connection closed")

    testCase "over HTTP/2 the multipart body is parsed by RequestBody.read" <| fun _ ->
      let app : WebPart =
        fun ctx ->
          let before = ctx.request.multiPartFields.Count
          (RequestBody.read (fun ctx -> OK (sprintf "%d|%d" before ctx.request.multiPartFields.Count) ctx)) ctx
      withOnDemand 65536L app (fun port ->
        use client = new HttpClient(DefaultRequestVersion = HttpVersion.Version20, DefaultVersionPolicy = HttpVersionPolicy.RequestVersionExact)
        use form = new MultipartFormDataContent()
        form.Add(new StringContent("hello"), "title")
        use request = new HttpRequestMessage(HttpMethod.Post, sprintf "http://127.0.0.1:%d/" port, Content = form, Version = HttpVersion.Version20, VersionPolicy = HttpVersionPolicy.RequestVersionExact)
        use response = client.SendAsync(request).Result
        Expect.equal response.Version HttpVersion.Version20 "HTTP/2"
        Expect.equal (response.Content.ReadAsStringAsync().Result) "0|1" "parsed on demand")
  ]

/// Answers with the uploads and fields of a multipart request.
let private describeParts : WebPart =
  RequestBody.read <| fun ctx ->
    let files =
      ctx.request.files
      |> Seq.map (fun f -> sprintf "[%s;%s;%s;%s]" f.fieldName f.fileName f.mimeType (File.ReadAllText f.tempFilePath))
      |> String.concat ""
    let fields = ctx.request.multiPartFields |> Seq.map (fun (k, v) -> sprintf "(%s=%s)" k v) |> String.concat ""
    OK ("parts:" + files + fields) ctx

[<Tests>]
let multipartPartsTests (_ : SuaveConfig) =
  let lines (xs : string list) = String.concat "\r\n" xs
  let part (headers : string list) (data : string) = lines ([ "--b" ] @ headers @ [ ""; data; "" ])
  let close = "--b--\r\n"
  let disposition ps = "Content-Disposition: form-data; name=\"f\"" + ps
  let mixed (headers : string list) (data : string) =
    part [ "Content-Disposition: form-data; name=\"m\""; "Content-Type: multipart/mixed; boundary=i" ]
      (lines ([ "--i" ] @ headers @ [ ""; data; "--i--" ])) + close

  /// Sends `body` with a Content-Length, body read before the web parts and on
  /// demand, and chunked, which is only accepted on demand. Each answer must
  /// arrive promptly: the client waits less than any server deadline.
  let expectAll boundary (body : string) (check : string -> string -> unit) =
    let head = sprintf "POST / HTTP/1.1\r\nHost: x\r\nConnection: close\r\nContent-Type: multipart/form-data%s\r\n" boundary
    let withLength = sprintf "%sContent-Length: %d\r\n\r\n%s" head body.Length body
    let chunk = if body = "" then "" else sprintf "%x\r\n%s\r\n" body.Length body
    let chunked = sprintf "%sTransfer-Encoding: chunked\r\n\r\n%s0\r\n\r\n" head chunk
    withOnDemand 65536L describeParts (fun port ->
      Globals.readRequestBodiesOnDemand <- false
      check "Content-Length" (exchange port withLength 5000)
      Globals.readRequestBodiesOnDemand <- true
      check "Content-Length, on demand" (exchange port withLength 5000)
      check "chunked" (exchange port chunked 5000))

  let gives name body (expected : string) =
    testCase name <| fun _ ->
      expectAll "; boundary=b" body (fun framing response ->
        Expect.stringStarts response "HTTP/1.1 200" framing
        Expect.stringEnds response ("\r\n\r\nparts:" + expected) framing)

  let refused name boundary body =
    testCase name <| fun _ ->
      expectAll boundary body (fun framing response -> Expect.stringStarts response "HTTP/1.1 400" framing)

  let octets = "Content-Type: application/octet-stream"
  let valid = part [ disposition "; filename=\"a.txt\""; octets ] "hi" + close

  testSequenced <| testList "multipart/form-data parts" [
    gives "an empty file with a name is an upload"
      (part [ disposition "; filename=\"a.txt\""; octets ] "" + close) "[f;a.txt;application/octet-stream;]"
    gives "a file input left empty is no upload"
      (part [ disposition "; filename=\"\""; octets ] "" + close) ""
    gives "a file input left empty is no upload without a Content-Type either"
      (part [ disposition "; filename=\"\"" ] "" + close) ""
    gives "a part with a file name and no Content-Type is a text/plain upload"
      (part [ disposition "; filename=\"a.txt\"" ] "hi" + close) "[f;a.txt;text/plain;hi]"
    gives "filename* alone makes a part an upload"
      (part [ disposition "; filename*=utf-8''a%20b.txt"; octets ] "hi" + close) "[f;a b.txt;application/octet-stream;hi]"
    gives "a part without a file name is a field, with or without a Content-Type"
      (part [ disposition "" ] "one" + part [ disposition ""; "Content-Type: text/plain" ] "two" + close) "(f=one)(f=two)"
    gives "a multipart/mixed file without a Content-Type is an upload"
      (mixed [ "Content-Disposition: attachment; filename=\"a.txt\"" ] "hi") "[m;a.txt;text/plain;hi]"
    gives "an empty multipart/mixed file with a name is an upload"
      (mixed [ "Content-Disposition: attachment; filename=\"a.txt\""; octets ] "") "[m;a.txt;application/octet-stream;]"
    gives "a multipart/mixed part without a file name is a field"
      (mixed [ "Content-Disposition: attachment" ] "hi") "(m=hi)"
    gives "a form with no parts is only the closing delimiter" close ""
    gives "a preamble and an epilogue are ignored" ("preamble\r\n" + valid + "epilogue") "[f;a.txt;application/octet-stream;hi]"

    refused "a boundary that is not in the body gets 400" "; boundary=other" valid
    refused "a missing boundary gets 400" "" valid
    refused "an empty boundary gets 400" "; boundary=" valid
    refused "an invalid boundary gets 400" "; boundary=%rfeo@" valid
    refused "a delimiter followed by something else gets 400" "; boundary=b" (valid.Replace("--b--", "--bXX"))
    refused "an empty body gets 400" "; boundary=b" ""
    refused "only an opening delimiter gets 400" "; boundary=b" "--b\r\n"
    refused "a body that ends after a later delimiter gets 400" "; boundary=b" (part [ disposition "" ] "one" + "--b\r\n")
    refused "a body that ends in a part's headers gets 400" "; boundary=b" ("--b\r\n" + disposition "" + "\r\n")
    refused "a body that ends before a multipart/mixed part's content gets 400" "; boundary=b"
      ("--b\r\n" + disposition "" + "\r\nContent-Type: multipart/mixed; boundary=i\r\n\r\n")
  ]

/// Announce a large body and upload it in pieces, each `pauseMs` after the
/// last, as a client that only reads the response once it has sent all it
/// has. Returns the pieces sent before a write failed, and the response.
let private slowUpload (port : int) (tls : bool) (head : string) (pieces : int) (pauseMs : int) =
  use client = new TcpClient()
  client.NoDelay <- true
  client.Connect(IPAddress.Loopback, port)
  use s : Stream =
    if tls then
      let ssl = new Security.SslStream(client.GetStream(), false, fun _ _ _ _ -> true)
      ssl.AuthenticateAsClient "localhost"
      ssl
    else client.GetStream()
  s.ReadTimeout <- 5000
  let bytes = Encoding.ASCII.GetBytes head
  s.Write(bytes, 0, bytes.Length)
  let piece : byte[] = Array.create 4096 120uy
  let mutable sent = 0
  let mutable writing = true
  while writing && sent < pieces do
    Thread.Sleep pauseMs
    try
      s.Write(piece, 0, piece.Length)
      sent <- sent + 1
    with _ -> writing <- false
  use received = new MemoryStream()
  let buffer = Array.zeroCreate 8192
  let mutable go = true
  while go do
    let n = try s.Read(buffer, 0, buffer.Length) with _ -> 0
    if n <= 0 then go <- false else received.Write(buffer, 0, n)
  sent, Encoding.ASCII.GetString(received.ToArray())

/// A stream that keeps a copy of every byte read through it.
type private InboundRecorder(inner : Stream) =
  inherit Stream()
  let received = new MemoryStream()
  member _.Received() = received.ToArray()
  override _.Read(buffer : byte[], offset : int, count : int) =
    let n = inner.Read(buffer, offset, count)
    received.Write(buffer, offset, n)
    n
  override _.Write(buffer : byte[], offset : int, count : int) = inner.Write(buffer, offset, count)
  override _.Flush() = inner.Flush()
  override _.CanRead = true
  override _.CanWrite = true
  override _.CanSeek = false
  override _.Length = raise (NotSupportedException())
  override _.Position with get () = raise (NotSupportedException()) and set _ = raise (NotSupportedException())
  override _.Seek(_, _) = raise (NotSupportedException())
  override _.SetLength _ = raise (NotSupportedException())

/// The content types of the TLS records in `bytes` (RFC 5246 §6.2.1).
let private tlsRecordTypes (bytes : byte[]) =
  let mutable i = 0
  [ while i + 5 <= bytes.Length do
      yield bytes.[i]
      i <- i + 5 + ((int bytes.[i + 3] <<< 8) ||| int bytes.[i + 4]) ]

let private bigPost = "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 50000000\r\n"

[<Tests>]
let lingeringCloseTests (_ : SuaveConfig) =
  /// Run a server that refuses every body over 1000 bytes with 413.
  let withSmallLimit (scheme : Protocol) (body : int -> unit) =
    let port = freePort ()
    let cfg =
      { defaultConfig with
          bindings = [ HttpBinding.create scheme IPAddress.Loopback (uint16 port) ]
          maxContentLength = 1000 }
    let ctx = runWith cfg (OK "ok")
    try body port finally disposeContext ctx

  let expectDelivered status (sent, response : string) =
    Expect.equal sent 20 "the whole upload was sent without a reset"
    Expect.stringStarts response ("HTTP/1.1 " + status) "the response arrived"
    Expect.stringContains response "Connection: close" "and says the connection closes"

  testSequenced <| testList "Lingering close" [
    testCase "a client still uploading gets the 413 of a refused body" <| fun _ ->
      withSmallLimit HTTP (fun port ->
        slowUpload port false (bigPost + "\r\n") 20 20 |> expectDelivered "413")

    testCase "a client still uploading gets the 413 over TLS" <| fun _ ->
      withSmallLimit (HTTPS (Suave.Tests.Proxy.loadTestCertificate ())) (fun port ->
        slowUpload port true (bigPost + "\r\n") 20 20 |> expectDelivered "413")

    testCase "a client still uploading a body no web part read gets the response" <| fun _ ->
      let saved = Globals.readRequestBodiesOnDemand
      Globals.readRequestBodiesOnDemand <- true
      let port = freePort ()
      let cfg =
        { defaultConfig with
            bindings = [ HttpBinding.createSimple HTTP "127.0.0.1" port ]
            maxContentLength = 100000000 }
      let ctx = runWith cfg (RequestErrors.UNAUTHORIZED "no")
      try
        slowUpload port false (bigPost + "\r\n") 20 20 |> expectDelivered "401"
        slowUpload port false (bigPost + "Connection: close\r\n\r\n") 20 20 |> expectDelivered "401"
      finally
        disposeContext ctx
        Globals.readRequestBodiesOnDemand <- saved

    testCase "a client that never stops sending is cut off" <| fun _ ->
      let saved = Globals.lingeringCloseTimeout
      Globals.lingeringCloseTimeout <- TimeSpan.FromMilliseconds 300.
      try
        withSmallLimit HTTP (fun port ->
          let sent, _ = slowUpload port false (bigPost + "\r\n") 250 20
          Expect.isGreaterThan sent 5 "read for a while"
          Expect.isLessThan sent 200 "then closed")
      finally
        Globals.lingeringCloseTimeout <- saved

    testCase "an HTTPS connection ends with close_notify" <| fun _ ->
      withSmallLimit (HTTPS (Suave.Tests.Proxy.loadTestCertificate ())) (fun port ->
        use client = new TcpClient()
        client.Connect(IPAddress.Loopback, port)
        let recorder = new InboundRecorder(client.GetStream())
        use ssl = new Security.SslStream(recorder, false, fun _ _ _ _ -> true)
        // TLS 1.2: record types stay visible, so an alert can be told apart
        // from application data without decrypting it.
        ssl.AuthenticateAsClient(Security.SslClientAuthenticationOptions(TargetHost = "localhost", EnabledSslProtocols = Security.Authentication.SslProtocols.Tls12))
        let request = Encoding.ASCII.GetBytes "GET / HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n"
        ssl.Write(request, 0, request.Length)
        use reader = new StreamReader(ssl)
        Expect.stringStarts (reader.ReadToEnd()) "HTTP/1.1 200" "served"
        Expect.contains (tlsRecordTypes (recorder.Received())) 21uy "an alert record (close_notify) before the connection closed")
  ]