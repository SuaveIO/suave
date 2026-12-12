module Suave.Tests.FastCgi

open System
open System.Collections.Generic
open System.IO
open System.Net
open System.Net.Http
open System.Net.Sockets
open System.Text
open System.Threading
open System.Threading.Tasks

open Expecto

open Suave
open Suave.FastCgi
open Suave.Testing

/// What the fake FastCGI application received for one request.
type private AppRequest =
  { parameters : Dictionary<string, string>
    stdin : byte[] }

let private readExact (s : Stream) (n : int) =
  let buffer = Array.zeroCreate n
  let mutable read = 0
  while read < n do
    let r = s.Read(buffer, read, n - read)
    if r <= 0 then raise (EndOfStreamException())
    read <- read + r
  buffer

let private decodeParams (bytes : byte[]) =
  let result = Dictionary<string, string>()
  let mutable i = 0
  let readLength () =
    if bytes.[i] < 128uy then
      i <- i + 1
      int bytes.[i - 1]
    else
      let n = ((int bytes.[i] &&& 0x7f) <<< 24) ||| (int bytes.[i + 1] <<< 16) ||| (int bytes.[i + 2] <<< 8) ||| int bytes.[i + 3]
      i <- i + 4
      n
  while i < bytes.Length do
    let nameLength = readLength ()
    let valueLength = readLength ()
    let name = Encoding.UTF8.GetString(bytes, i, nameLength)
    let value = Encoding.UTF8.GetString(bytes, i + nameLength, valueLength)
    result.[name] <- value
    i <- i + nameLength + valueLength
  result

let private writeRecord (s : Stream) (recordType : byte) (content : byte[]) =
  // Contents over the record limit are split, and a little padding is added
  // to check that the client skips it.
  let mutable offset = 0
  let mutable first = true
  while first || offset < content.Length do
    first <- false
    let n = min 65535 (content.Length - offset)
    let padding = (8 - n % 8) % 8
    s.Write([| 1uy; recordType; 0uy; 1uy; byte (n >>> 8); byte n; byte padding; 0uy |], 0, 8)
    s.Write(content, offset, n)
    s.Write(Array.zeroCreate padding, 0, padding)
    offset <- offset + n

/// Read one request from `s` and answer it with the records `respond`
/// returns. False when the connection closed before a whole request arrived.
let private serveOne (s : Stream) (respond : AppRequest -> (byte * byte[]) list) =
  try
    let parameters = new MemoryStream()
    let stdin = new MemoryStream()
    let mutable stdinDone = false
    while not stdinDone do
      let h = readExact s 8
      let length = (int h.[4] <<< 8) ||| int h.[5]
      let content = readExact s (length + int h.[6])
      match h.[1] with
      | 4uy -> parameters.Write(content, 0, length)
      | 5uy -> if length = 0 then stdinDone <- true else stdin.Write(content, 0, length)
      | _ -> ()
    let request = { parameters = decodeParams (parameters.ToArray()); stdin = stdin.ToArray() }
    for (recordType, content) in respond request do
      writeRecord s recordType content
    s.Flush()
    true
  with _ -> false

/// A FastCGI application on a loopback port: reads one request per
/// connection and answers with the records `respond` returns.
let private startFakeApp (respond : AppRequest -> (byte * byte[]) list) : int * CancellationTokenSource =
  let cts = new CancellationTokenSource()
  let listener = new TcpListener(IPAddress.Loopback, 0)
  listener.Start()
  let port = (listener.LocalEndpoint :?> IPEndPoint).Port
  let handle (client : TcpClient) =
    use client = client
    serveOne (client.GetStream()) respond |> ignore
  let loop () : Task =
    task {
      try
        while not cts.IsCancellationRequested do
          let! client = listener.AcceptTcpClientAsync cts.Token
          Task.Run(fun () -> handle client) |> ignore
      with _ -> ()
      listener.Stop()
    }
  Task.Run(Func<Task>(loop)) |> ignore
  port, cts

/// The same application on a named pipe.
let private startFakePipeApp (respond : AppRequest -> (byte * byte[]) list) : string * CancellationTokenSource =
  let name = "suave-fastcgi-" + Guid.NewGuid().ToString("N")
  let cts = new CancellationTokenSource()
  let loop () : Task =
    task {
      try
        while not cts.IsCancellationRequested do
          let server = new Pipes.NamedPipeServerStream(name, Pipes.PipeDirection.InOut, Pipes.NamedPipeServerStream.MaxAllowedServerInstances, Pipes.PipeTransmissionMode.Byte, Pipes.PipeOptions.Asynchronous)
          do! server.WaitForConnectionAsync cts.Token
          Task.Run(fun () -> (use server = server in serveOne server respond |> ignore)) |> ignore
      with _ -> ()
    }
  Task.Run(Func<Task>(loop)) |> ignore
  name, cts

let private stdout (text : string) = 6uy, Encoding.UTF8.GetBytes text
let private stderr (text : string) = 7uy, Encoding.UTF8.GetBytes text
let private endRequest (protocolStatus : byte) = 3uy, [| 0uy; 0uy; 0uy; 0uy; protocolStatus; 0uy; 0uy; 0uy |]

/// Run as a FastCGI worker process listening on `address` (`host:port`), one
/// request at a time, answering each with its process id: what the tests of
/// `spawn` start, through `dotnet Suave.Tests.dll --fake-fastcgi-worker`.
let runFakeWorker (address : string) =
  let i = address.LastIndexOf ':'
  let listener = new TcpListener(IPAddress.Parse(address.Substring(0, i)), int (address.Substring(i + 1)))
  listener.Start()
  let pid = Environment.ProcessId
  while true do
    use client = listener.AcceptTcpClient()
    serveOne (client.GetStream()) (fun _ ->
      [ 6uy, Encoding.UTF8.GetBytes(sprintf "Content-Type: text/plain\r\n\r\npid=%d" pid); 3uy, Array.zeroCreate 8 ])
    |> ignore
  0

let private freePort () =
  let l = new TcpListener(IPAddress.Loopback, 0)
  l.Start()
  let port = (l.LocalEndpoint :?> IPEndPoint).Port
  l.Stop()
  port

/// A document root with a few scripts and a static file.
let private documentRoot =
  lazy (
    let root = Path.Combine(Path.GetTempPath(), "suave-fastcgi-" + Guid.NewGuid().ToString("N"))
    Directory.CreateDirectory(Path.Combine(root, "blog")) |> ignore
    for file in [ "index.php"; "info.php"; "blog/index.php"; "image.png" ] do
      File.WriteAllText(Path.Combine(root, file), "")
    root)

/// Run Suave with `fastCgiWith` (options changed by `configure`) in front of
/// the application at `appPort`, falling through to "static".
let private withSuave (configure : FastCgiOptions -> FastCgiOptions) (appPort : int) (body : HttpClient -> string -> unit) =
  let port = freePort ()
  let cfg = { defaultConfig with bindings = [ HttpBinding.createSimple HTTP "127.0.0.1" port ] }
  let options = configure (fastCgiOptions (IPEndPoint(IPAddress.Loopback, appPort)) documentRoot.Value)
  let ctx = runWith cfg (choose [ fastCgiWith options; Successful.OK "static" ])
  try
    use client = new HttpClient(new HttpClientHandler(AllowAutoRedirect = false))
    body client (sprintf "http://127.0.0.1:%d" port)
  finally
    disposeContext ctx

/// The parameters and body of the last request the application saw, with an
/// application that answers every request with `text`.
let private recordingApp (text : string) =
  let last = ref None
  let port, cts = startFakeApp (fun request -> last.Value <- Some request; [ stdout text; endRequest 0uy ])
  port, cts, last

let private get (client : HttpClient) (url : string) =
  client.GetAsync(url).Result

let private bodyOf (response : HttpResponseMessage) =
  response.Content.ReadAsStringAsync().Result

/// The whole response to a request sent as raw bytes, so its path reaches
/// Suave unnormalized.
let private rawGet (baseUrl : string) (path : string) =
  let uri = Uri baseUrl
  use client = new TcpClient()
  client.Connect(IPAddress.Loopback, uri.Port)
  let s = client.GetStream()
  let request = Encoding.ASCII.GetBytes(sprintf "GET %s HTTP/1.1\r\nHost: 127.0.0.1\r\nConnection: close\r\n\r\n" path)
  s.Write(request, 0, request.Length)
  use reader = new StreamReader(s)
  reader.ReadToEnd()

[<Tests>]
let fastCgiTests (_ : SuaveConfig) =
  let ok = "Content-Type: text/plain\r\n\r\nok"
  testSequenced <| testList "FastCGI" [
    testCase "runs a script and returns its status, headers and body" <| fun _ ->
      let appPort, cts = startFakeApp (fun _ -> [ stdout "Status: 201 Created\r\nX-App: yes\r\nContent-Type: text/plain\r\n\r\nhello"; endRequest 0uy ])
      use _ = cts
      withSuave id appPort (fun client url ->
        let response = get client (url + "/info.php")
        Expect.equal (int response.StatusCode) 201 "status from the Status header"
        Expect.equal (response.Headers.GetValues "X-App" |> Seq.head) "yes" "header passed through"
        Expect.equal (string response.Content.Headers.ContentType) "text/plain" "content type"
        Expect.equal (bodyOf response) "hello" "body")

    testCase "sends the CGI variables, and HTTP_ variables for safe header names" <| fun _ ->
      let appPort, cts, last = recordingApp ok
      use _ = cts
      withSuave id appPort (fun client url ->
        use request = new HttpRequestMessage(HttpMethod.Get, url + "/info.php?a=1&b=2")
        request.Headers.TryAddWithoutValidation("X-Custom", "v") |> ignore
        request.Headers.TryAddWithoutValidation("X_Spoof", "s") |> ignore
        request.Headers.TryAddWithoutValidation("Proxy", "http://evil.example") |> ignore
        use response = client.SendAsync(request).Result
        Expect.equal (int response.StatusCode) 200 "served"
        let p = last.Value.Value.parameters
        let port = (Uri url).Port
        Expect.equal p.["GATEWAY_INTERFACE"] "CGI/1.1" "gateway"
        Expect.equal p.["REQUEST_METHOD"] "GET" "method"
        Expect.equal p.["SCRIPT_NAME"] "/info.php" "script name"
        Expect.equal p.["SCRIPT_FILENAME"] (documentRoot.Value + "/info.php") "script file"
        Expect.equal p.["DOCUMENT_ROOT"] documentRoot.Value "document root"
        Expect.equal p.["REQUEST_URI"] "/info.php?a=1&b=2" "request uri"
        Expect.equal p.["QUERY_STRING"] "a=1&b=2" "query"
        Expect.equal p.["SERVER_PORT"] (string port) "server port"
        Expect.equal p.["REMOTE_ADDR"] "127.0.0.1" "remote address"
        Expect.equal p.["HTTP_X_CUSTOM"] "v" "header variable"
        Expect.isFalse (p.ContainsKey "HTTP_X_SPOOF") "a header with an underscore is dropped"
        Expect.isFalse (p.ContainsKey "HTTP_PROXY") "Proxy is dropped (httpoxy)"
        Expect.isFalse (p.ContainsKey "PATH_INFO") "no path info"
        Expect.isFalse (p.ContainsKey "HTTPS") "not https")

    testCase "splits PATH_INFO after the script and uses the index for directories" <| fun _ ->
      let appPort, cts, last = recordingApp ok
      use _ = cts
      withSuave id appPort (fun client url ->
        get client (url + "/blog/index.php/2024/post") |> ignore
        let p = last.Value.Value.parameters
        Expect.equal p.["SCRIPT_NAME"] "/blog/index.php" "script"
        Expect.equal p.["PATH_INFO"] "/2024/post" "path info"
        get client (url + "/blog/") |> ignore
        Expect.equal last.Value.Value.parameters.["SCRIPT_NAME"] "/blog/index.php" "index for a directory")

    testCase "a front controller script runs every request" <| fun _ ->
      let appPort, cts, last = recordingApp ok
      use _ = cts
      withSuave (fun o -> { o with script = Some "/index.php"; parameters = [ "HTTPS", "on"; "APP_ENV", "test" ] }) appPort (fun client url ->
        Expect.equal (bodyOf (get client (url + "/some/route?x=1"))) "ok" "served by the script"
        let p = last.Value.Value.parameters
        Expect.equal p.["SCRIPT_NAME"] "/index.php" "script"
        Expect.equal p.["REQUEST_URI"] "/some/route?x=1" "request uri"
        Expect.equal p.["HTTPS"] "on" "extra parameter"
        Expect.equal p.["APP_ENV"] "test" "extra parameter")

    testCase "requests without an existing script fall through to the next WebPart" <| fun _ ->
      let appPort, cts, last = recordingApp ok
      use _ = cts
      withSuave id appPort (fun client url ->
        Expect.equal (bodyOf (get client (url + "/image.png"))) "static" "not a script"
        Expect.equal (bodyOf (get client (url + "/missing.php"))) "static" "missing script"
        Expect.equal (bodyOf (get client (url + "/image.png/x.php"))) "static" "script name under a file"
        Expect.stringContains (rawGet url "/%2e%2e/info.php") "static" "dot segments"
        Expect.isNone last.Value "the application was never asked")

    testCase "with on-demand bodies the body reaches the application as sent, chunked too" <| fun _ ->
      let appPort, cts, last = recordingApp ok
      use _ = cts
      let saved = Globals.readRequestBodiesOnDemand
      Globals.readRequestBodiesOnDemand <- true
      try
        withSuave id appPort (fun client url ->
          use form = new MultipartFormDataContent()
          form.Add(new StringContent("hello"), "title")
          form.Add(new ByteArrayContent(Encoding.ASCII.GetBytes "file-content"), "upload", "a.txt")
          let bytes = form.ReadAsByteArrayAsync().Result
          for chunked in [ false; true ] do
            use content = new ByteArrayContent(bytes)
            content.Headers.ContentType <- form.Headers.ContentType
            use request = new HttpRequestMessage(HttpMethod.Post, url + "/info.php", Content = content)
            if chunked then request.Headers.TransferEncodingChunked <- Nullable true
            let response = client.SendAsync(request).Result
            Expect.equal (int response.StatusCode) 200 "served"
            let r = last.Value.Value
            Expect.equal r.stdin bytes (sprintf "the body as the client sent it (chunked: %b)" chunked)
            Expect.equal r.parameters.["CONTENT_TYPE"] (string form.Headers.ContentType) "its own boundary"
            Expect.equal r.parameters.["CONTENT_LENGTH"] (string bytes.Length) "its length")
      finally
        Globals.readRequestBodiesOnDemand <- saved

    testCase "the request body is sent as STDIN with its type and length" <| fun _ ->
      let appPort, cts, last = recordingApp ok
      use _ = cts
      withSuave id appPort (fun client url ->
        use content = new StringContent("a=1&b=2", Encoding.ASCII, "application/x-www-form-urlencoded")
        client.PostAsync(url + "/info.php", content).Result |> ignore
        let r = last.Value.Value
        Expect.equal (Encoding.ASCII.GetString r.stdin) "a=1&b=2" "body"
        Expect.stringStarts r.parameters.["CONTENT_TYPE"] "application/x-www-form-urlencoded" "content type"
        Expect.equal r.parameters.["CONTENT_LENGTH"] "7" "content length")

    testCase "large bodies cross record boundaries both ways" <| fun _ ->
      let big = String('x', 150000)
      let last = ref 0
      let appPort, cts = startFakeApp (fun r -> last.Value <- r.stdin.Length; [ stdout "Content-Type: text/plain\r\n\r\n"; stdout big; endRequest 0uy ])
      use _ = cts
      withSuave id appPort (fun client url ->
        use content = new ByteArrayContent(Array.create 200000 1uy)
        let response = client.PostAsync(url + "/info.php", content).Result
        Expect.equal (bodyOf response) big "response body"
        Expect.equal last.Value 200000 "request body")

    testCase "a multipart body Suave parsed is rebuilt for the application" <| fun _ ->
      let appPort, cts, last = recordingApp ok
      use _ = cts
      withSuave id appPort (fun client url ->
        use form = new MultipartFormDataContent()
        form.Add(new StringContent("hello"), "title")
        let file = new ByteArrayContent(Encoding.ASCII.GetBytes "file-content")
        file.Headers.ContentType <- Headers.MediaTypeHeaderValue "text/plain"
        form.Add(file, "upload", "a.txt")
        client.PostAsync(url + "/info.php", form).Result |> ignore
        let r = last.Value.Value
        let contentType = r.parameters.["CONTENT_TYPE"]
        Expect.stringStarts contentType "multipart/form-data; boundary=" "multipart type"
        let boundary = contentType.Substring("multipart/form-data; boundary=".Length)
        let body = Encoding.UTF8.GetString r.stdin
        Expect.stringContains body "Content-Disposition: form-data; name=\"title\"\r\n\r\nhello\r\n" "field"
        Expect.stringContains body "name=\"upload\"; filename=\"a.txt\"\r\nContent-Type: text/plain\r\n\r\nfile-content\r\n" "file part"
        Expect.stringContains body "file-content" "file content"
        Expect.isTrue (body.EndsWith(sprintf "--%s--\r\n" boundary)) "closing delimiter"
        Expect.equal r.parameters.["CONTENT_LENGTH"] (string r.stdin.Length) "content length")

    testCase "Location without Status is a 302, and Content-Length is kept" <| fun _ ->
      let appPort, cts = startFakeApp (fun r ->
        if r.parameters.["SCRIPT_NAME"] = "/index.php" then [ stdout "Location: /next\r\n\r\n"; endRequest 0uy ]
        else [ stdout "Content-Length: 5\r\nContent-Type: text/plain\r\n\r\nhello"; endRequest 0uy ])
      use _ = cts
      withSuave id appPort (fun client url ->
        let redirect = get client (url + "/index.php")
        Expect.equal (int redirect.StatusCode) 302 "redirect"
        Expect.equal (string redirect.Headers.Location) "/next" "location"
        let fixedLength = get client (url + "/info.php")
        Expect.equal fixedLength.Content.Headers.ContentLength (Nullable 5L) "content length"
        Expect.equal (bodyOf fixedLength) "hello" "body")

    testCase "the application's error stream goes to onStderr" <| fun _ ->
      let logged = ResizeArray<string>()
      let appPort, cts = startFakeApp (fun _ -> [ stderr "PHP Warning: oops"; stdout ok; endRequest 0uy ])
      use _ = cts
      withSuave (fun o -> { o with onStderr = fun _ text -> lock logged (fun () -> logged.Add text) }) appPort (fun client url ->
        Expect.equal (bodyOf (get client (url + "/info.php"))) "ok" "served"
        Expect.equal (List.ofSeq logged) [ "PHP Warning: oops" ] "logged")

    testCase "an unreachable application is a 502, a malformed response too" <| fun _ ->
      withSuave id (freePort ()) (fun client url ->
        Expect.equal (int (get client (url + "/info.php")).StatusCode) 502 "unreachable")
      let appPort, cts = startFakeApp (fun _ -> [ stdout "not a header\r\n\r\nbody"; endRequest 0uy ])
      use _ = cts
      withSuave id appPort (fun client url ->
        Expect.equal (int (get client (url + "/info.php")).StatusCode) 502 "malformed")

    testCase "runs requests over a named pipe" <| fun _ ->
      let name, cts = startFakePipeApp (fun r -> [ stdout ("Content-Type: text/plain\r\n\r\n" + r.parameters.["SCRIPT_NAME"]); endRequest 0uy ])
      use _ = cts
      let port = freePort ()
      let cfg = { defaultConfig with bindings = [ HttpBinding.createSimple HTTP "127.0.0.1" port ] }
      let ctx = runWith cfg (fastCgi (NamedPipeEndPoint name) documentRoot.Value)
      try
        use client = new HttpClient()
        Expect.equal (client.GetStringAsync(sprintf "http://127.0.0.1:%d/info.php" port).Result) "/info.php" "served over the pipe"
      finally
        disposeContext ctx

    testCase "an overloaded application is a 503, a slow one a 504" <| fun _ ->
      let appPort, cts = startFakeApp (fun _ -> [ endRequest 2uy ])
      use _ = cts
      withSuave id appPort (fun client url ->
        Expect.equal (int (get client (url + "/info.php")).StatusCode) 503 "overloaded")
      let slowPort, slowCts = startFakeApp (fun _ -> Thread.Sleep 2000; [ stdout ok; endRequest 0uy ])
      use _ = slowCts
      withSuave (fun o -> { o with timeout = TimeSpan.FromMilliseconds 200. }) slowPort (fun client url ->
        Expect.equal (int (get client (url + "/info.php")).StatusCode) 504 "timeout")
    ]

/// What the workers wrote and why requests failed, for failure messages.
let private poolLog = Collections.Concurrent.ConcurrentQueue<string>()

/// Options that start this test assembly as fake FastCGI workers.
let private fakeWorkers (workers : int) =
  let assembly = typeof<AppRequest>.Assembly.Location
  { fastCgiProcessOptions "dotnet" with
      onOutput = fun line -> poolLog.Enqueue("worker: " + line)
      arguments = [ assembly; "--fake-fastcgi-worker" ]
      listenArguments = fun address -> [ address ]
      workers = workers
      startTimeout = TimeSpan.FromSeconds 30. }

let private pidOf (client : HttpClient) (url : string) =
  let response = client.GetAsync(url + "/info.php").Result
  Expect.equal (int response.StatusCode) 200 "served"
  let body = bodyOf response
  Expect.stringStarts body "pid=" "answered by a worker"
  int (body.Substring 4)

let private exited' (timeoutMs : int) (pid : int) =
  try (Diagnostics.Process.GetProcessById pid).WaitForExit timeoutMs
  with :? ArgumentException -> true

let private exited (pid : int) = exited' 5000 pid

/// Run as a server process that starts two fake workers, asks each for its
/// process id, writes them to `file` and waits to be killed:
/// `dotnet Suave.Tests.dll --fake-fastcgi-host <file>`.
let runFakeHost (file : string) =
  let pool = spawn (fakeWorkers 2)
  let port = freePort ()
  let cfg = { defaultConfig with bindings = [ HttpBinding.createSimple HTTP "127.0.0.1" port ] }
  let ctx = runWith cfg (fastCgi pool documentRoot.Value)
  use client = new HttpClient()
  let pids = [ for _ in 1 .. 6 -> pidOf client (sprintf "http://127.0.0.1:%d" port) ] |> List.distinct
  File.WriteAllText(file, String.Join(" ", pids))
  ignore ctx
  Thread.Sleep Timeout.Infinite
  0

[<Tests>]
let fastCgiSpawnTests (_ : SuaveConfig) =
  /// Run Suave in front of `pool`.
  let withPool (pool : FastCgiPool) (body : HttpClient -> string -> unit) =
    let port = freePort ()
    let cfg = { defaultConfig with bindings = [ HttpBinding.createSimple HTTP "127.0.0.1" port ] }
    let options = { fastCgiOptions pool documentRoot.Value with onError = fun _ ex -> poolLog.Enqueue("request: " + string ex) }
    let ctx = runWith cfg (fastCgiWith options)
    try
      try
        use client = new HttpClient()
        body client (sprintf "http://127.0.0.1:%d" port)
      with ex ->
        failtestf "%s\n%s" ex.Message (String.Join("\n", poolLog))
    finally
      poolLog.Clear()
      disposeContext ctx

  testSequenced <| testList "FastCGI spawn" [
    testCase "workers serve requests and are replaced after maxRequests, without failures" <| fun _ ->
      use pool = spawn { fakeWorkers 1 with maxRequests = 3 }
      withPool pool (fun client url ->
        let pids = [ for _ in 1 .. 7 -> pidOf client url ]
        Expect.equal (pids |> List.take 3 |> List.distinct |> List.length) 1 "one worker for the first three"
        Expect.equal (pids |> List.distinct |> List.length) 3 "replaced after every third request"
        Expect.isTrue (exited pids.Head) "the replaced worker stopped")

    testCase "a worker that dies is restarted" <| fun _ ->
      use pool = spawn (fakeWorkers 1)
      withPool pool (fun client url ->
        let mutable current = pidOf client url
        for _ in 1 .. 3 do
          let first = current
          // Wait on the handle the kill used: on Windows, looking the process
          // up again can fail while it is still exiting and its port still
          // accepts connections.
          use worker = Diagnostics.Process.GetProcessById first
          worker.Kill()
          Expect.isTrue (worker.WaitForExit 5000) "killed"
          current <- pidOf client url
          Expect.notEqual current first "a new worker answers")

    testCase "requests are spread over the workers" <| fun _ ->
      use pool = spawn (fakeWorkers 2)
      Expect.equal pool.ProcessIds.Length 2 "two workers"
      withPool pool (fun client url ->
        let pids = [ for _ in 1 .. 6 -> pidOf client url ] |> List.distinct
        Expect.equal pids.Length 2 "both workers answered")

    testCase "disposing the pool stops its workers" <| fun _ ->
      let pool = spawn (fakeWorkers 2)
      // The ids the workers report themselves: outside Windows, ProcessIds
      // are those of the shells that run them.
      let mutable workerPids = []
      withPool pool (fun client url -> workerPids <- [ for _ in 1 .. 6 -> pidOf client url ] |> List.distinct)
      let poolPids = pool.ProcessIds
      (pool :> IDisposable).Dispose()
      for pid in workerPids @ poolPids do Expect.isTrue (exited pid) "worker stopped"

    testCase "workers stop when the server process is killed" <| fun _ ->
      let file = Path.GetTempFileName()
      let host =
        Diagnostics.Process.Start(
          Diagnostics.ProcessStartInfo("dotnet", [ typeof<AppRequest>.Assembly.Location; "--fake-fastcgi-host"; file ],
                                       UseShellExecute = false, RedirectStandardOutput = true, RedirectStandardError = true))
      try
        let deadline = DateTime.UtcNow.AddSeconds 60.
        while (FileInfo file).Length = 0L && DateTime.UtcNow < deadline do Thread.Sleep 100
        let workerPids = (File.ReadAllText file).Split(' ', StringSplitOptions.RemoveEmptyEntries) |> Array.map int
        Expect.equal workerPids.Length 2 "the host started two workers"
        for pid in workerPids do Expect.isFalse (exited' 0 pid) "worker running"
        // Kill only the host, as a crash or `kill -9` would.
        host.Kill false
        for pid in workerPids do Expect.isTrue (exited' 10000 pid) "worker stopped with the host"
      finally
        try host.Kill true with _ -> ()
        File.Delete file

    testCase "spawn fails when a worker never listens" <| fun _ ->
      let options = { fastCgiProcessOptions "dotnet" with arguments = [ "--version" ]; listenArguments = (fun _ -> []); workers = 1 }
      Expect.throwsT<InvalidOperationException> (fun () -> spawn options |> ignore) "the worker exited without listening"
  ]