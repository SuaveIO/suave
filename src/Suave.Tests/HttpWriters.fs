module Suave.Tests.HttpWriters

open Expecto

open System
open System.IO
open System.Linq
open System.Net.Sockets

open Suave
open Suave.Operators
open Suave.Successful
open Suave.Writers
open Suave.Utils

open Suave.Tests.TestUtilities
open Suave.Testing

[<Tests>]
let errorWrapper (_ : SuaveConfig) =
  let createOutput errorHandler =
    let runtime = { HttpRuntime.empty with errorHandler = errorHandler }
    HttpOutput(Unchecked.defaultof<_>, runtime), runtime
  let run workflow = Async.RunSynchronously(workflow, timeout = 5000)

  testList "HttpOutput error wrapper" [
    testCase "execution stays lazy and repeatable for handled and unhandled results" <| fun _ ->
      let mutable executions = 0
      let mutable errors = 0
      let output, _ = createOutput (fun _ _ _ -> errors <- errors + 1; async.Return None)
      let wrapped = output.executeTask (async {
        executions <- executions + 1
        return Some HttpContext.empty
      })
      Expect.equal executions 0 "Constructing the wrapper must not execute the workflow"
      for iteration in 1 .. 2 do
        Expect.isSome (run wrapped) "Preserve handled results"
        Expect.equal executions iteration "Each execution runs the workflow again"
      Expect.isNone (run (output.executeTask (async.Return None))) "Preserve unhandled results"
      Expect.equal errors 0 "Successful workflows must not invoke error handling"

    testCase "sync and delayed faults preserve handler arguments and recovery" <| fun _ ->
      for original in [ InvalidOperationException("fault") :> exn; OperationCanceledException("raised exception") :> exn ] do
        for delayed in [ false; true ] do
          let mutable calls = 0
          let mutable capturedContext = None
          let output, runtime = createOutput (fun error message context ->
            calls <- calls + 1
            Expect.isTrue (Object.ReferenceEquals(error, original)) "Pass the original exception"
            Expect.equal message "request failed" "Preserve the diagnostic message"
            capturedContext <- Some context
            async {
              do! Async.Sleep 1
              return Some context
            })
          let result =
            output.executeTask (async {
              if delayed then do! Async.Sleep 1
              return raise original
            }) |> run
          Expect.isSome result "Await and return the handler's recovery workflow"
          Expect.equal calls 1 "Invoke the error handler exactly once"
          let context = capturedContext |> Option.get
          Expect.isTrue (Object.ReferenceEquals(context.runtime, runtime)) "Use the configured runtime"
          Expect.isTrue (Object.ReferenceEquals(context.connection, output.Connection)) "Use the current connection"
          Expect.equal context.request.rawPath HttpContext.empty.request.rawPath "Keep the existing empty error context"

    testCase "faults in the error handler propagate without recursive handling" <| fun _ ->
      for delayed in [ false; true ] do
        let mutable calls = 0
        let handlerError = InvalidOperationException("handler fault")
        let output, _ = createOutput (fun _ _ _ ->
          calls <- calls + 1
          if delayed then async {
            do! Async.Sleep 1
            return raise handlerError
          }
          else raise handlerError)
        let caught =
          try
            output.executeTask (async { return raise (Exception "workflow fault") }) |> run |> ignore
            None
          with error -> Some error
        Expect.isTrue (caught |> Option.exists (fun error -> Object.ReferenceEquals(error, handlerError))) "Propagate the handler exception"
        Expect.equal calls 1 "Do not recursively invoke the handler"

    testCase "cancellation continuations bypass the error handler" <| fun _ ->
      let mutable calls = 0
      let output, _ = createOutput (fun _ _ _ -> calls <- calls + 1; async.Return None)
      let workflow = Async.FromContinuations(fun (_, _, cancel) -> cancel (OperationCanceledException "cancel"))
      Expect.throwsT<OperationCanceledException> (fun () -> output.executeTask workflow |> run |> ignore) "Preserve cancellation"
      Expect.equal calls 0 "Cancellation must not become an error response"

    testCase "ambient cancellation is preserved before and during execution" <| fun _ ->
      for preCanceled in [ false; true ] do
        use cancellation = new System.Threading.CancellationTokenSource()
        let mutable calls = 0
        let mutable started = false
        let output, _ = createOutput (fun _ _ _ -> calls <- calls + 1; async.Return None)
        if preCanceled then cancellation.Cancel()
        let pending = Async.StartImmediateAsTask(output.executeTask (async {
          started <- true
          do! Async.Sleep 10000
          return Some HttpContext.empty
        }), cancellationToken = cancellation.Token)
        Expect.equal started (not preCanceled) "Respect cancellation before entering the workflow"
        cancellation.Cancel()
        Expect.throwsT<System.Threading.Tasks.TaskCanceledException>
          (fun () -> pending.WaitAsync(TimeSpan.FromSeconds 5.).GetAwaiter().GetResult() |> ignore)
          "Cancel without waiting for the sleep to finish"
        Expect.isTrue pending.IsCanceled "Keep the Task canceled rather than faulted"
        Expect.equal calls 0 "Ambient cancellation bypasses the handler"

    testCase "execution context is captured at execution rather than construction" <| fun _ ->
      let ambient = System.Threading.AsyncLocal<string>()
      let output, _ = createOutput (fun error _ _ -> async { return raise error })
      ambient.Value <- "construction"
      let wrapped = output.executeTask (async {
        do! Async.Sleep 1
        Expect.equal ambient.Value "execution" "Flow the caller's execution context through suspension"
        return None
      })
      ambient.Value <- "execution"
      Expect.isNone (run wrapped) "The workflow completes normally"
  ]

[<Tests>]
let asyncCompletion (_ : SuaveConfig) =
  // HttpOutput runs web parts through AsyncCompletion with the error handler as
  // `recover`; it must behave like `async.TryWith(workflow, recover)`.
  let await (pending : System.Threading.Tasks.ValueTask<'T>) =
    pending.AsTask().WaitAsync(TimeSpan.FromSeconds 5.).GetAwaiter().GetResult()

  testList "AsyncCompletion recovery" [
    testCase "results pass through without recovery, also when reused" <| fun _ ->
      let mutable calls = 0
      let completion = AsyncCompletion<int>(Some (fun _ -> calls <- calls + 1; async.Return -1))
      for delayed in [ false; true; false ] do
        let result = completion.Start(async {
          if delayed then do! Async.Sleep 1
          return 42 }) |> await
        Expect.equal result 42 "Return the workflow's result"
      Expect.equal calls 0 "Do not recover successful workflows"

    testCase "sync and delayed faults are recovered once with the original exception" <| fun _ ->
      let completion = AsyncCompletion<int>(Some (fun ex -> async {
        do! Async.Sleep 1
        return (if ex.Message = "fault" then 7 else -1) }))
      for delayed in [ false; true; false; true ] do
        let result = completion.Start(async {
          if delayed then do! Async.Sleep 1
          return raise (InvalidOperationException "fault") }) |> await
        Expect.equal result 7 "Return the recovery result"

    testCase "faults in recovery propagate without recursive recovery" <| fun _ ->
      for delayed in [ false; true ] do
        let mutable calls = 0
        let recoveryError = InvalidOperationException "recovery fault"
        let completion = AsyncCompletion<int>(Some (fun _ ->
          calls <- calls + 1
          if delayed then async {
            do! Async.Sleep 1
            return raise recoveryError }
          else raise recoveryError))
        for _ in 1 .. 2 do
          let caught =
            try completion.Start(async { return raise (Exception "workflow fault") }) |> await |> ignore; None
            with error -> Some error
          Expect.isTrue (caught |> Option.exists (fun error -> Object.ReferenceEquals(error, recoveryError))) "Propagate the recovery exception"
        Expect.equal calls 2 "Recover once per run"

    testCase "cancellation continuations bypass recovery" <| fun _ ->
      let mutable calls = 0
      let completion = AsyncCompletion<int>(Some (fun _ -> calls <- calls + 1; async.Return -1))
      let workflow = Async.FromContinuations(fun (_, _, cancel) -> cancel (OperationCanceledException "cancel"))
      Expect.throwsT<OperationCanceledException> (fun () -> completion.Start workflow |> await |> ignore) "Preserve cancellation"
      Expect.equal (completion.Start(async.Return 1) |> await) 1 "Remain usable after cancellation"
      Expect.equal calls 0 "Cancellation must not be recovered"
  ]

[<Tests>]
let cookies cfg =
  let runWithConfig = runWith cfg

  let basicCookie =
    { name     = "mycookie"
      value    = "42"
      expires  = None
      domain   = None
      path     = Some "/"
      httpOnly = false
      secure   = false
      sameSite = None }

  let ip, port =
    let binding = SuaveConfig.firstBinding cfg
    string binding.socketBinding.ip,
    int binding.socketBinding.port

  testList "Cookies basic tests" [
    testCase "cookie data makes round trip" <| fun _ ->
      Assert.Equal("expecting cookie value"
      , "42"
      , (reqCookies HttpMethod.GET "/" None
        (runWithConfig (Cookie.setCookie basicCookie >=> OK "test")))
          .GetCookies(Uri(sprintf "http://%s" ip)).[0].Value)

    testCase "cookie name makes round trip" <| fun _ ->
      Assert.Equal("expecting cookie name"
      , "mycookie"
      , (reqCookies HttpMethod.GET "/" None
          (runWithConfig (Cookie.setCookie basicCookie >=> OK "test")))
          .GetCookies(Uri(sprintf "http://%s" ip)).[0].Name)

    testCase "http_only cookie is http_only" <| fun _ ->
      Assert.Equal("expecting http_only"
      , true
      , (reqCookies HttpMethod.GET "/" None
        (runWithConfig (Cookie.setCookie { basicCookie with httpOnly = true } >=> OK "test")))
          .GetCookies(Uri(sprintf "http://%s" ip)).[0].HttpOnly)
  ]

[<Tests>]
let headers cfg =
  let runWithConfig = runWith cfg

  let requestHeaders () =
    let ip, port =
      let binding = SuaveConfig.firstBinding cfg
      string binding.socketBinding.ip,
      int binding.socketBinding.port

    use client = new TcpClient(ip, port)
    let outputData = ASCII.bytes (sprintf "GET / HTTP/1.1\r\nHost: %s\r\nConnection: Close\r\n\r\n" ip)
    use stream = client.GetStream()
    stream.Write(outputData, 0, outputData.Length)

    use streamReader = new StreamReader(stream)

    let splitHeader (line: string) =
      let ind = line.IndexOf(':')
      let name = line.Substring(0, ind)
      let value = line.Substring(ind + 1)
      name.Trim(), value.Trim()

    // skip 200 OK
    streamReader.ReadLine() |> ignore

    // read header lines
    let rec loop hdrs =
      let line = streamReader.ReadLine()
      if line.Equals("") then (List.rev hdrs)
      else
        let name, value = splitHeader line
        loop ((name, value) :: hdrs)
    loop []

  let getRespHeaders key =
    List.filter (fst >> (String.equalsCaseInsensitive key))

  let getRespHeader key =
    getRespHeaders key >> List.head

  testList "addHeader,setHeader,setHeaderValue tests" [
    testCase "setHeader adds header if it was not there" <| fun _ ->
      let ctx = runWithConfig (Writers.setHeader "X-Custom-Header" "value" >=> OK "test")

      withContext (fun _ ->
        let hdrs = requestHeaders ()
        Assert.Equal(
          "expecting header value",
          [ "X-Custom-Header", "value" ],
          hdrs |> getRespHeaders "X-Custom-Header"))
        ctx

    testCase "setHeader rewrites all instances of header with new single value" <| fun _ ->
      let ctx =
        runWithConfig
          (Writers.setHeader "X-Custom-Header" "first"
           >=> Writers.setHeader "X-Custom-Header" "second"
           >=> Writers.setHeader "x-custom-header" "third"
           >=> OK "test")

      withContext (fun _ ->
        let hdrs = requestHeaders ()
        Assert.Equal(
          "expecting header value",
          "third",
          hdrs |> getRespHeader "X-Custom-Header" |> snd))
        ctx

    testCase "addHeader adds header and preserves the order" <| fun _ ->
      let ctx =
        runWithConfig
          (Writers.addHeader "X-Custom-Header" "first"
           >=> Writers.addHeader "X-Custom-Header" "second"
           >=> OK "test")

      withContext (fun _ ->
        let hdrs = requestHeaders ()
        Assert.Equal(
          "expecting headers value",
          [ "X-Custom-Header", "first"
            "X-Custom-Header", "second"],
          hdrs |> getRespHeaders "X-Custom-Header"))
        ctx

    testCase "setHeaderValue sets the first by-key found header's value so it includes the value" <| fun _ ->
      let ctx =
        runWithConfig
          (Writers.addHeader "Vary" "Accept-Encoding"
           // e.g. in Suave.Locale:
           >=> Writers.setHeaderValue "Vary" "Accept-Language"
           // later, e.g. in Logibit.Hawk, since this turned out to be authenticated
           // content:
           >=> Writers.setHeaderValue "Vary" "Authorization"
           // note on the above:
           // with Hawk it will turn out to be a cache-busting mechanism since
           // the Authorization header includes a nonce and a timestamp
           // but it's the semantically correct interpretation.
           // Meanwhile, the Cookie header gets changed as the cookie ages and
           // expires.
           >=> Writers.setHeaderValue "Vary" "Cookie"
           // Note: it's up to the client to use optimistic concurrency control
           // on its side for data requested under Hawk authorization
           >=> OK "test")

      withContext (fun _ ->
        let hdrs = requestHeaders ()
        Assert.Equal(
          "expecting headers value",
          ["Vary", "Accept-Encoding,Accept-Language,Authorization,Cookie"],
          hdrs |> getRespHeaders "Vary"))
        ctx

    testCase "setHeaderValue only modifies ONE of the found headers; the first one" <| fun _ ->
      let ctx =
        runWithConfig
          (Writers.addHeader "Vary" "Accept-Encoding"
           >=> Writers.addHeader "vary" "Accept-Language"
           >=> Writers.setHeaderValue "Vary" "Authorization"
           >=> Writers.setHeaderValue "vary" "Cookie"
           >=> OK "test")

      withContext (fun _ ->
        let hdrs = requestHeaders ()
        Assert.Equal(
          "expecting headers value",
          [ "vary", "Accept-Encoding,Authorization,Cookie"
            "vary", "Accept-Language"
          ],
          hdrs |> getRespHeaders "Vary"))
        ctx

    testCase "setHeader adds Server header with hideHeader = true" <| fun _ ->
      let ctx = runWith { cfg with hideHeader = true } (Writers.setHeader "Server" "My custom value" >=> OK "test")

      withContext (fun _ ->
        let hdrs = requestHeaders ()
        Assert.Equal(
          "expecting Server header value",
          [ "Server", "My custom value" ],
          hdrs |> getRespHeaders "Server"))
        ctx
  ]

[<Tests>]
let responseHeadValidation cfg =
  /// The whole response to a GET of `path`, read until the server closes.
  let rawGet path =
    let binding = SuaveConfig.firstBinding cfg
    let ip = string binding.socketBinding.ip
    use client = new TcpClient(ip, int binding.socketBinding.port)
    client.ReceiveTimeout <- 5000
    use stream = client.GetStream()
    let request = ASCII.bytes (sprintf "GET %s HTTP/1.1\r\nHost: %s\r\nConnection: close\r\n\r\n" path ip)
    stream.Write(request, 0, request.Length)
    use reader = new StreamReader(stream)
    reader.ReadToEnd()

  let get config app path =
    let ctx = runWith config app
    withContext (fun _ -> rawGet path) ctx

  let refused name app =
    testCase name <| fun _ ->
      let response = get cfg app "/"
      Expect.stringStarts response "HTTP/1.1 500 " "the response should be replaced by a 500"
      Expect.isFalse (response.Contains "evil") "nothing of the invalid response may be written"

  testList "response head validation" [
    refused "a CR LF in a header value is refused"
      (setHeader "X-Note" "a\r\nSet-Cookie: evil=1" >=> OK "evil body")
    refused "a bare LF in a header value is refused"
      (setHeader "X-Note" "a\nevil: 1" >=> OK "evil body")
    refused "a header name that is not a token is refused"
      (setHeader "X-Note: evil\r\nX" "1" >=> OK "evil body")
    refused "a CR LF in the reason phrase is refused"
      (OK "evil body" >=> fun ctx ->
        async.Return (Some { ctx with response = { ctx.response with status = { code = 200; reason = "OK\r\nevil: 1" } } }))

    testCase "the error handler answers for an invalid response" <| fun _ ->
      let seen = ref ""
      let handler (ex : exn) _ (ctx : HttpContext) =
        seen.Value <- ex.Message
        RequestErrors.BAD_REQUEST "handled" ctx
      let response = get { cfg with errorHandler = handler } (setHeader "X-Note" "a\r\nevil: 1" >=> OK "evil body") "/"
      Expect.stringStarts response "HTTP/1.1 400 " "the error handler's response should be sent"
      Expect.stringContains seen.Value "X-Note" "the exception should name the header"

    testCase "an invalid error handler response falls back to a bare 500" <| fun _ ->
      let handler _ _ (ctx : HttpContext) = (setHeader "X-Also" "b\r\nevil: 2" >=> OK "evil handler") ctx
      let response = get { cfg with errorHandler = handler } (setHeader "X-Note" "a\r\nevil: 1" >=> OK "evil body") "/"
      Expect.stringStarts response "HTTP/1.1 500 " "a bare 500 should be sent"
      Expect.isFalse (response.Contains "evil") "neither invalid response may be written"

    testCase "redirect HTML-encodes the location in its body" <| fun _ ->
      let response = get cfg (Redirection.redirect "/next?a=1&b=\"><script>x</script>") "/"
      Expect.stringStarts response "HTTP/1.1 302 " "a redirect"
      let body = response.Substring(response.IndexOf "\r\n\r\n")
      Expect.isFalse (body.Contains "<script>") "the location must not become markup"
      Expect.stringContains body "&quot;&gt;&lt;script&gt;" "the location should be HTML-encoded"

    testCase "directory listings HTML-encode names and leave out dot-files" <| fun _ ->
      let root = Path.Combine(Path.GetTempPath(), "suave-dir-" + Guid.NewGuid().ToString("N"))
      Directory.CreateDirectory(Path.Combine(root, ".hidden")) |> ignore
      File.WriteAllText(Path.Combine(root, ".env"), "SECRET=1")
      let hostile = if Path.DirectorySeparatorChar = '/' then "<img src=x onerror=alert(1)>.txt" else "a&b.txt"
      File.WriteAllText(Path.Combine(root, hostile), "x")
      try
        let response = get cfg (Files.dir root) "/"
        Expect.stringStarts response "HTTP/1.1 200 " "the listing should be served"
        Expect.isFalse (response.Contains ".hidden") "a dot-directory should not be listed"
        Expect.isFalse (response.Contains ".env") "a dot-file should not be listed"
        Expect.stringContains response (Net.WebUtility.HtmlEncode hostile) "the file name should be HTML-encoded"
        Expect.isFalse (response.Contains "<img") "the file name must not become markup"
      finally
        Directory.Delete(root, true)
  ]

[<Tests>]
let requestResponseCorrectness cfg =
  /// Send `request` as is and return everything the server sends until it
  /// closes the connection (or 5 s pass).
  let rawExchange config app (request : string) =
    let ctx = runWith config app
    withContext (fun _ ->
      let binding = SuaveConfig.firstBinding config
      use client = new TcpClient(string binding.socketBinding.ip, int binding.socketBinding.port)
      client.ReceiveTimeout <- 5000
      use stream = client.GetStream()
      let bytes = ASCII.bytes request
      stream.Write(bytes, 0, bytes.Length)
      let received = Text.StringBuilder()
      let buffer = Array.zeroCreate<byte> 4096
      let mutable closed = false
      while not closed do
        let n = try stream.Read(buffer, 0, buffer.Length) with _ -> -1
        if n <= 0 then closed <- true
        else received.Append(Text.Encoding.UTF8.GetString(buffer, 0, n)) |> ignore
      received.ToString()) ctx

  let get path headers =
    sprintf "GET %s HTTP/1.1\r\nHost: localhost\r\n%sConnection: close\r\n\r\n" path
      (headers |> List.map (fun (k, v) -> k + ": " + v + "\r\n") |> String.concat "")

  let body (response : string) = response.Substring(response.IndexOf "\r\n\r\n" + 4)

  /// A temp file with a fixed modification time, for conditional requests.
  let withFile f =
    let path = Path.Combine(Path.GetTempPath(), "suave-cond-" + Guid.NewGuid().ToString("N") + ".txt")
    File.WriteAllText(path, "0123456789")
    File.SetLastWriteTimeUtc(path, DateTime(2024, 1, 2, 3, 4, 5, DateTimeKind.Utc))
    try f path finally File.Delete path

  let lastModified (path : string) = DateTimeOffset(FileInfo(path).LastWriteTime).ToString("R")

  testList "request and response correctness" [
    testCase "request.path decodes percent-escapes but keeps '+'" <| fun _ ->
      let response = rawExchange cfg (request (fun r -> OK r.path)) (get "/c%2B%2B/a+b" [])
      Expect.equal (body response) "/c++/a+b" "path"

    testCase "request.host handles bracketed IPv6 literals" <| fun _ ->
      let host raw = { HttpRequest.empty with rawHost = raw }.host
      Expect.equal (host "[::1]") "[::1]" "IPv6 without port"
      Expect.equal (host "[::1]:8080") "[::1]" "IPv6 with port"
      Expect.equal (host "example.com:8080") "example.com" "name with port"
      Expect.equal (host "example.com") "example.com" "name"

    testCase "a web part's Connection: close ends the connection" <| fun _ ->
      let request = "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"
      let watch = Diagnostics.Stopwatch.StartNew()
      let response = rawExchange cfg (setHeader "Connection" "close" >=> OK "bye") request
      Expect.stringContains response "bye" "response sent"
      Expect.isLessThan watch.Elapsed (TimeSpan.FromSeconds 4.) "then the server closed the connection"

    testCase "a request no web part handles gets 404 and the connection stays usable" <| fun _ ->
      let unhandled : WebPart = fun _ -> async.Return None
      let pipelined = "GET /a HTTP/1.1\r\nHost: localhost\r\n\r\n" + get "/b" []
      let response = rawExchange cfg unhandled pipelined
      let count = response.Split("HTTP/1.1 404 ").Length - 1
      Expect.equal count 2 "both requests answered with 404"

    testCase "a 304 has no Content-Length" <| fun _ ->
      withFile (fun path ->
        let response = rawExchange cfg (Files.file path) (get "/" [ "If-None-Match", Files.fileEtag path ])
        Expect.stringStarts response "HTTP/1.1 304 " "not modified"
        Expect.isFalse (response.ToLowerInvariant().Contains "content-length") "no Content-Length")

    testCase "If-Modified-Since is ignored when If-None-Match is present" <| fun _ ->
      withFile (fun path ->
        let response =
          rawExchange cfg (Files.file path)
            (get "/" [ "If-None-Match", "\"other\""; "If-Modified-Since", DateTimeOffset.UtcNow.AddDays(1.).ToString("R") ])
        Expect.stringStarts response "HTTP/1.1 200 " "the non-matching tag decides")

    testCase "an invalid If-Modified-Since is ignored" <| fun _ ->
      withFile (fun path ->
        let response = rawExchange cfg (Files.file path) (get "/" [ "If-Modified-Since", "yesterday" ])
        Expect.stringStarts response "HTTP/1.1 200 " "served, not 400")

    testCase "If-Range with the current date honours the range" <| fun _ ->
      withFile (fun path ->
        let response = rawExchange cfg (Files.file path) (get "/" [ "Range", "bytes=0-1"; "If-Range", lastModified path ])
        Expect.stringStarts response "HTTP/1.1 206 " "partial content"
        Expect.equal (body response) "01" "the range")

    testCase "If-Range with another date or a weak tag sends the whole file" <| fun _ ->
      withFile (fun path ->
        for condition in [ DateTimeOffset(2020, 1, 1, 0, 0, 0, TimeSpan.Zero).ToString("R"); Files.fileEtag path ] do
          let response = rawExchange cfg (Files.file path) (get "/" [ "Range", "bytes=0-1"; "If-Range", condition ])
          Expect.stringStarts response "HTTP/1.1 200 " condition
          Expect.equal (body response) "0123456789" "the whole file")

    testCase "a junk HTTP version gets 400 when HTTP/2 is disabled" <| fun _ ->
      let response = rawExchange { cfg with http2Enabled = false } (OK "x") "GET / JUNK\r\nHost: localhost\r\n\r\n"
      Expect.stringStarts response "HTTP/1.1 400 " "400"

    testCase "connections are no longer closed by age by default" <| fun _ ->
      Expect.equal defaultConfig.maxConnectionAgeSeconds 0 "no age limit"

    testCase "cookie parsing keeps one-character names and '=' in values" <| fun _ ->
      let parsed = Cookie.parseCookies "a=1; bc=2" |> List.map (fun c -> c.name, c.value)
      Expect.equal parsed [ "a", "1"; "bc", "2" ] "both cookies"
      let set = Cookie.parseResultCookie "s=YWJj==; Path=/"
      Expect.equal set.value "YWJj==" "base64 padding kept"
  ]

[<Tests>]
let cookiesAndCompression cfg =
  /// Send `request` as is; everything the server sends until it closes.
  let rawExchange app (request : string) =
    let ctx = runWith cfg app
    withContext (fun _ ->
      let binding = SuaveConfig.firstBinding cfg
      use client = new TcpClient(string binding.socketBinding.ip, int binding.socketBinding.port)
      client.ReceiveTimeout <- 5000
      use stream = client.GetStream()
      let bytes = ASCII.bytes request
      stream.Write(bytes, 0, bytes.Length)
      use ms = new MemoryStream()
      let buffer = Array.zeroCreate<byte> 4096
      let mutable closed = false
      while not closed do
        let n = try stream.Read(buffer, 0, buffer.Length) with _ -> -1
        if n <= 0 then closed <- true else ms.Write(buffer, 0, n)
      Text.Encoding.Latin1.GetString(ms.ToArray())) ctx

  let get headers =
    sprintf "GET / HTTP/1.1\r\nHost: localhost\r\n%sConnection: close\r\n\r\n"
      (headers |> List.map (fun (k, v) -> k + ": " + v + "\r\n") |> String.concat "")

  let head (response : string) = response.Substring(0, response.IndexOf "\r\n\r\n").ToLowerInvariant()

  let text = String.replicate 100 "compress me "
  let png = Array.create 2000 7uy

  testSequenced <| testList "cookies and compression" [
    testCase "a corrupt auth cookie redirects to the login page and is cleared" <| fun _ ->
      let app = Authentication.authenticateWithLogin Cookie.CookieLife.Session "/login" (OK "in")
      for value in [ "@@@not-base64@@@"; "AAAA" ] do
        let response = rawExchange app (get [ "Cookie", "auth=" + value ])
        Expect.stringStarts response "HTTP/1.1 302 " (value + ": redirected, not 500 or 400")
        Expect.stringContains (head response) "location: /login" "to the login page"
        Expect.stringContains (head response) "set-cookie: auth=" "the cookie is cleared"

    testCase "a corrupt state cookie starts a fresh state" <| fun _ ->
      let app = State.CookieStateStore.statefulForSession >=> OK "ok"
      let response = rawExchange app (get [ "Cookie", "st=AAAA" ])
      Expect.stringStarts response "HTTP/1.1 200 " "served with a new state"

    testCase "secretboxOpen reports a message shorter than its HMAC" <| fun _ ->
      let key = Crypto.generateStdKey ()
      match Crypto.secretboxOpen key [| 1uy; 2uy; 3uy |] with
      | Choice2Of2 (Crypto.TruncatedMessage _) -> ()
      | other -> failtestf "expected TruncatedMessage, got %A" other

    testCase "Accept-Encoding q-values are honoured" <| fun _ ->
      Expect.equal (Compression.negotiateAlgorithm "gzip;q=0, deflate") (Some Compression.Deflate) "gzip refused"
      Expect.equal (Compression.negotiateAlgorithm "gzip;q=0.5, deflate") (Some Compression.Deflate) "deflate preferred"
      Expect.equal (Compression.negotiateAlgorithm "gzip, deflate") (Some Compression.GZIP) "gzip on a tie"
      Expect.equal (Compression.negotiateAlgorithm "*;q=0.1") (Some Compression.GZIP) "wildcard"
      Expect.equal (Compression.negotiateAlgorithm "gzip;q=0, deflate;q=0") None "nothing acceptable"
      Expect.equal (Compression.negotiateAlgorithm "br") None "nothing we have"

    testCase "responses built by web parts are not compressed by default" <| fun _ ->
      let response = rawExchange (OK text) (get [ "Accept-Encoding", "gzip" ])
      Expect.isFalse ((head response).Contains "content-encoding") "plain"
      Expect.isFalse ((head response).Contains "vary") "no Vary: the response does not vary"

    testCase "Writers.compress opts a response in: gzipped, with Vary" <| fun _ ->
      let response = rawExchange (Writers.compress >=> OK text) (get [ "Accept-Encoding", "gzip" ])
      Expect.stringContains (head response) "content-encoding: gzip" "gzipped"
      Expect.stringContains (head response) "vary: accept-encoding" "Vary"

    testCase "an opted-in response carries Vary even when this client gets the plain body" <| fun _ ->
      let response = rawExchange (Writers.compress >=> OK text) (get [])
      Expect.isFalse ((head response).Contains "content-encoding") "plain"
      Expect.stringContains (head response) "vary: accept-encoding" "Vary"

    testCase "compressDynamicResponses compresses without opting in" <| fun _ ->
      Compression.compressDynamicResponses <- true
      try
        let response = rawExchange (OK text) (get [ "Accept-Encoding", "gzip" ])
        Expect.stringContains (head response) "content-encoding: gzip" "gzipped"
      finally
        Compression.compressDynamicResponses <- false

    testCase "gzip;q=0 gets no gzip" <| fun _ ->
      let response = rawExchange (Writers.compress >=> OK text) (get [ "Accept-Encoding", "gzip;q=0" ])
      Expect.isFalse ((head response).Contains "content-encoding") "plain"

    testCase "already-compressed types are not compressed" <| fun _ ->
      let app = Writers.compress >=> Writers.setMimeType "image/png" >=> Successful.ok png
      let response = rawExchange app (get [ "Accept-Encoding", "gzip" ])
      Expect.isFalse ((head response).Contains "content-encoding") "png sent as is"
      Expect.isFalse ((head response).Contains "vary") "no Vary"

    testCase "a response with its own Content-Encoding is left alone" <| fun _ ->
      let app = Writers.compress >=> Writers.setHeader "Content-Encoding" "br" >=> OK text
      let response = rawExchange app (get [ "Accept-Encoding", "gzip" ])
      Expect.stringContains (head response) "content-encoding: br" "its own encoding"
      Expect.isFalse ((head response).Contains "content-encoding: gzip") "not gzipped on top"
  ]

[<Tests>]
let cookieSealing (cfg : SuaveConfig) =
  let key = Crypto.generateStdKey ()
  let now = DateTimeOffset.UtcNow
  let msg = Text.Encoding.UTF8.GetBytes "session data"
  let sealed purpose expires =
    match Crypto.seal key purpose expires msg with
    | Choice1Of2 s -> s
    | Choice2Of2 e -> failtestf "seal failed: %A" e
  let isAltered = function Choice2Of2 (Crypto.AlteredOrCorruptMessage _) -> true | _ -> false

  testList "cookie sealing" [
    testCase "sealed data opens with the same key and purpose" <| fun _ ->
      match Crypto.unseal key "auth" now (sealed "auth" (Some (now.AddHours 1.))) with
      | Choice1Of2 plain -> Expect.equal plain msg "round trip"
      | Choice2Of2 e -> failtestf "unseal failed: %A" e

    testCase "sealed data does not open for another purpose" <| fun _ ->
      Expect.isTrue (isAltered (Crypto.unseal key "st" now (sealed "auth" None))) "auth value as st"

    testCase "sealed data does not open with another key" <| fun _ ->
      Expect.isTrue (isAltered (Crypto.unseal (Crypto.generateStdKey ()) "auth" now (sealed "auth" None))) "other key"

    testCase "sealed data does not open once expired" <| fun _ ->
      match Crypto.unseal key "auth" now (sealed "auth" (Some (now.AddSeconds -1.))) with
      | Choice2Of2 (Crypto.ExpiredMessage _) -> ()
      | other -> failtestf "expected ExpiredMessage, got %A" other

    testCase "altered sealed data does not open" <| fun _ ->
      let s = sealed "auth" None
      s.[20] <- s.[20] ^^^ 1uy
      Expect.isTrue (isAltered (Crypto.unseal key "auth" now s)) "one bit flipped"

    testCase "the old secretbox format does not open" <| fun _ ->
      match Crypto.secretbox key msg with
      | Choice1Of2 old -> Expect.isTrue (isAltered (Crypto.unseal key "auth" now old)) "legacy cookie refused"
      | Choice2Of2 e -> failtestf "secretbox failed: %A" e

    testCase "a cookie's value does not open under another cookie name" <| fun _ ->
      let auth, _ = Cookie.generateCookies key "auth" (Cookie.MaxAge (TimeSpan.FromHours 1.)) false msg
      let copied = Map.ofList [ "st", { auth with name = "st" } ]
      match Cookie.readCookies key "st" copied with
      | Choice2Of2 (Cookie.DecryptionError _) -> ()
      | other -> failtestf "expected a decryption error, got %A" other

    testCase "an expired cookie does not open" <| fun _ ->
      let auth, _ = Cookie.generateCookies key "auth" (Cookie.MaxAge (TimeSpan.FromSeconds -1.)) false msg
      match Cookie.readCookies key "auth" (Map.ofList [ "auth", auth ]) with
      | Choice2Of2 (Cookie.DecryptionError (Crypto.ExpiredMessage _)) -> ()
      | other -> failtestf "expected ExpiredMessage, got %A" other

    testCase "an authenticated request re-seals its cookie" <| fun _ ->
      let data = Text.Encoding.UTF8.GetBytes "sessionid\n127.0.0.1\nagent"
      let auth, _ = Cookie.generateCookies cfg.serverKey "auth" Cookie.Session false data
      let app = Authentication.authenticateWithLogin Cookie.Session "/login" (OK "in")
      let ctx = runWith cfg app
      let response =
        withContext (fun _ ->
          let binding = SuaveConfig.firstBinding cfg
          use client = new TcpClient(string binding.socketBinding.ip, int binding.socketBinding.port)
          client.ReceiveTimeout <- 5000
          use stream = client.GetStream()
          let request = sprintf "GET / HTTP/1.1\r\nHost: localhost\r\nCookie: auth=%s\r\nConnection: close\r\n\r\n" auth.value
          let bytes = ASCII.bytes request
          stream.Write(bytes, 0, bytes.Length)
          use reader = new StreamReader(stream)
          reader.ReadToEnd()) ctx
      Expect.stringStarts response "HTTP/1.1 200 " "authenticated"
      let setAuth =
        response.Split("\r\n")
        |> Array.tryFind (fun l -> l.StartsWith("Set-Cookie: auth=", StringComparison.OrdinalIgnoreCase))
      match setAuth with
      | Some line -> Expect.isFalse (line.Contains auth.value) "a newly sealed value, not the same one"
      | None -> failtest "the cookie should be written again"
  ]

[<Tests>]
let absoluteLifetime (_ : SuaveConfig) =
  let key = Crypto.generateStdKey ()
  let t0 = DateTimeOffset(2026, 1, 1, 0, 0, 0, TimeSpan.Zero)
  let at (time : TimeSpan) = t0.Add time
  let minutes (m : float) = TimeSpan.FromMinutes m
  /// Run `f` with the clock at `time` and `Suave.Cookie.absoluteLifetime` at `lifetime`.
  let run (lifetime : TimeSpan option) (time : TimeSpan) f =
    let clock, previous = Globals.utcNow, Suave.Cookie.absoluteLifetime
    Globals.utcNow <- (fun () -> at time)
    Suave.Cookie.absoluteLifetime <- lifetime
    try f ()
    finally
      Globals.utcNow <- clock
      Suave.Cookie.absoluteLifetime <- previous
  let issue lifetime time relativeExpiry =
    run lifetime time (fun () -> fst (Cookie.generateCookies key "auth" relativeExpiry false (Text.Encoding.UTF8.GetBytes "session")))
  /// The cookie `cookieState` writes back for a request that carries `cookie`.
  let refresh lifetime time relativeExpiry (cookie : HttpCookie) =
    run lifetime time (fun () ->
      let state = Cookie.CookiesState.create key "auth" "auth-state" relativeExpiry false
      let request = { HttpRequest.empty with headers = Collections.Generic.List<string * string>([ "cookie", "auth=" + cookie.value ]) }
      let app = Cookie.cookieState state (fun () -> failtest "the cookie should be read") (fun e -> failtestf "the cookie should open: %A" e) succeed
      match Async.RunSynchronously (app { HttpContext.empty with request = request; userState = Collections.Generic.Dictionary() }) with
      | Some ctx ->
        ctx.response.headers
        |> List.pick (fun (name, value) ->
            if name.Equals("Set-Cookie", StringComparison.OrdinalIgnoreCase) && value.StartsWith "auth=" then Some (Suave.Cookie.parseResultCookie value)
            else None)
      | None -> failtest "cookieState should succeed")
  let opens lifetime time (cookie : HttpCookie) =
    run lifetime time (fun () ->
      match Cookie.readCookies key "auth" (Map.ofList [ "auth", cookie ]) with
      | Choice1Of2 _ -> true
      | Choice2Of2 (Cookie.DecryptionError (Crypto.ExpiredMessage _)) -> false
      | other -> failtestf "expected the cookie to open or be expired, got %A" other)
  let hour = Some (TimeSpan.FromHours 1.)
  let halfHour = Cookie.MaxAge (minutes 30.)

  testSequenced <| testList "cookie absolute lifetime" [
    testCase "a session ends absoluteLifetime after it began, however active" <| fun _ ->
      let mutable cookie = issue hour TimeSpan.Zero halfHour
      for m in [ 20.; 40.; 55. ] do
        cookie <- refresh hour (minutes m) halfHour cookie
      Expect.isTrue (opens hour (minutes 59.) cookie) "within the lifetime"
      Expect.isFalse (opens hour (minutes 61.) cookie) "past the lifetime, although refreshed 6 minutes ago"

    testCase "without absoluteLifetime an active session does not end, and the cookie keeps its format" <| fun _ ->
      let mutable cookie = issue None TimeSpan.Zero halfHour
      for m in 1. .. 9. do
        cookie <- refresh None (minutes (20. * m)) halfHour cookie
      Expect.isTrue (opens None (minutes 190.) cookie) "three hours on"
      let raw = Convert.FromBase64String(cookie.value.Replace('_', '+').Replace('!', '/').Replace('$', '='))
      Expect.equal raw.[0] 2uy "the format earlier versions read"

    testCase "a cookie issued before absoluteLifetime was set counts from its next use" <| fun _ ->
      let day = Cookie.MaxAge (TimeSpan.FromDays 1.)
      let old = issue None TimeSpan.Zero day
      Expect.isTrue (opens hour (minutes 300.) old) "still opens"
      let first = refresh hour (minutes 300.) day old
      let later = refresh hour (minutes 350.) day first
      Expect.isTrue (opens hour (minutes 359.) later) "within an hour of its first use"
      Expect.isFalse (opens hour (minutes 361.) later) "an hour after its first use"

    testCase "lowering absoluteLifetime applies to cookies already issued" <| fun _ ->
      let day = Cookie.MaxAge (TimeSpan.FromDays 1.)
      let cookie = issue (Some (TimeSpan.FromHours 10.)) TimeSpan.Zero day
      Expect.isTrue (opens (Some (TimeSpan.FromHours 10.)) (minutes 120.) cookie) "within ten hours"
      Expect.isFalse (opens hour (minutes 120.) cookie) "past the new one hour"
  ]