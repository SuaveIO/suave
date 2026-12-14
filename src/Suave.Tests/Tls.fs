module Suave.Tests.Tls

open System
open System.Diagnostics
open System.IO
open System.Net
open System.Net.Security
open System.Net.Sockets
open System.Security.Authentication
open System.Security.Cryptography
open System.Security.Cryptography.X509Certificates
open System.Text
open System.Threading
open System.Threading.Tasks

open Expecto

open Suave

/// A self-signed, in-memory certificate for the TLS binding (the shipped
/// `suave.p12` is SHA-1/1024-bit and modern OpenSSL rejects it).
let private createCertificateFor (name : string) =
  use rsa = RSA.Create 2048
  let req =
    CertificateRequest("CN=" + name, rsa, HashAlgorithmName.SHA256, RSASignaturePadding.Pkcs1)
  let sanBuilder = SubjectAlternativeNameBuilder()
  sanBuilder.AddIpAddress IPAddress.Loopback
  sanBuilder.AddDnsName name
  req.CertificateExtensions.Add(sanBuilder.Build())
  let cert =
    req.CreateSelfSigned(DateTimeOffset.UtcNow.AddMinutes -5.0, DateTimeOffset.UtcNow.AddHours 1.0)
  // Round-trip through PKCS#12 so the private key handle survives on every OS.
  X509CertificateLoader.LoadPkcs12(cert.Export X509ContentType.Pkcs12, (null : string))

let private createTestCertificate () = createCertificateFor "localhost"

let private freePort () =
  let listener = new TcpListener(IPAddress.Loopback, 0)
  listener.Start()
  let port = (listener.LocalEndpoint :?> IPEndPoint).Port
  listener.Stop()
  port

/// Run `body` against a server with the given TLS scheme on an ephemeral loopback port.
let private withTlsServer (scheme : Protocol) (handshakeTimeout : TimeSpan) (body : int -> unit) =
  let port = freePort ()
  use cts = new CancellationTokenSource()
  let config =
    { defaultConfig with
        bindings = [ HttpBinding.create scheme IPAddress.Loopback (uint16 port) ]
        cancellationToken = cts.Token }
  // A process-wide setting; the suite runs sequenced, so restore it afterwards.
  let previousTimeout = Tcp.tlsHandshakeTimeout
  Tcp.tlsHandshakeTimeout <- handshakeTimeout
  let ready, serverTask = Web.startWebServerAsync config (Successful.OK "hello")
  ready |> Async.RunSynchronously |> ignore
  try
    body port
  finally
    cts.Cancel()
    try serverTask.Wait(TimeSpan.FromSeconds 5.0) |> ignore with _ -> ()
    Tcp.tlsHandshakeTimeout <- previousTimeout

/// Run `body` against an HTTPS server with one certificate on an ephemeral loopback port.
let private withHttpsServer (handshakeTimeout : TimeSpan) (body : int -> unit) =
  withTlsServer (HTTPS (createTestCertificate ())) handshakeTimeout body

/// Make one HTTPS request for `serverName`, accepting any certificate, and
/// return the certificate's subject and the raw response. An empty name sends
/// no SNI. Every socket operation is bounded so a stuck server fails the test
/// instead of hanging the run.
let private getTlsFor (serverName : string) (port : int) : string * string =
  use client = new TcpClient()
  client.ReceiveTimeout <- 10000
  client.SendTimeout <- 10000
  client.Connect(IPAddress.Loopback, port)
  use ssl =
    new SslStream(client.GetStream(), false, RemoteCertificateValidationCallback(fun _ _ _ _ -> true))
  let opts = SslClientAuthenticationOptions()
  opts.TargetHost <- serverName
  opts.EnabledSslProtocols <- SslProtocols.Tls12 ||| SslProtocols.Tls13
  ssl.AuthenticateAsClient opts
  let subject = ssl.RemoteCertificate.Subject
  let host = if serverName = "" then "localhost" else serverName
  let req = Encoding.ASCII.GetBytes(sprintf "GET / HTTP/1.1\r\nHost: %s\r\nConnection: close\r\n\r\n" host)
  ssl.Write(req, 0, req.Length)
  ssl.Flush()
  use ms = new MemoryStream()
  let buf = Array.zeroCreate 4096
  let mutable reading = true
  while reading do
    let n = ssl.Read(buf, 0, buf.Length)
    if n <= 0 then reading <- false
    else ms.Write(buf, 0, n)
  subject, Encoding.ASCII.GetString(ms.ToArray())

let private getTls (port : int) : string = getTlsFor "localhost" port |> snd

/// `getTls`, failing if it does not finish within `limit`.
let private getTlsWithin (limit : TimeSpan) (port : int) =
  let request = Task.Run(fun () -> getTls port)
  Expect.isTrue (request.Wait limit) (sprintf "the HTTPS request did not complete within %O" limit)
  request.Result

[<Tests>]
let tlsTests (_ : SuaveConfig) =
  testList "TLS" [
    // An idle connection used to stall the TLS handshake on the accept loop,
    // so with one acceptor the whole HTTPS binding stopped accepting.
    testCase "a client that never starts the TLS handshake does not block other clients" <| fun _ ->
      withHttpsServer (TimeSpan.FromSeconds 30.0) <| fun port ->
        use idle = new TcpClient()
        idle.Connect(IPAddress.Loopback, port)
        // Let the server accept the idle connection first.
        Thread.Sleep 200
        let response = getTlsWithin (TimeSpan.FromSeconds 5.0) port
        Expect.stringStarts response "HTTP/1.1 200" "the second client is served"
        Expect.stringContains response "hello" "the second client gets the body"

    testCase "a stalled TLS handshake is closed after Tcp.tlsHandshakeTimeout" <| fun _ ->
      withHttpsServer (TimeSpan.FromMilliseconds 500.0) <| fun port ->
        use idle = new TcpClient()
        idle.ReceiveTimeout <- 10000
        idle.Connect(IPAddress.Loopback, port)
        let watch = Stopwatch.StartNew()
        let closed =
          try idle.GetStream().Read(Array.zeroCreate 16, 0, 16) = 0
          with :? IOException -> true
        watch.Stop()
        Expect.isTrue closed "the server closes the connection"
        Expect.isLessThan watch.Elapsed (TimeSpan.FromSeconds 5.0) "the connection is closed after the handshake timeout, not the read timeout"
        // The connection went back to the pool and the binding still serves.
        let response = getTlsWithin (TimeSpan.FromSeconds 5.0) port
        Expect.stringStarts response "HTTP/1.1 200" "the binding still serves requests"

    testCase "a failed TLS handshake closes the socket and recycles the connection" <| fun _ ->
      withHttpsServer (TimeSpan.FromSeconds 10.0) <| fun port ->
        // Clients that send plain HTTP instead of a ClientHello fail the
        // handshake at once; the server must close each socket (it used to
        // leave it open) and return its connection to the pool.
        let watch = Stopwatch.StartNew()
        for _ in 1 .. 20 do
          use bad = new TcpClient()
          bad.ReceiveTimeout <- 5000
          bad.Connect(IPAddress.Loopback, port)
          let junk = Encoding.ASCII.GetBytes "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"
          bad.GetStream().Write(junk, 0, junk.Length)
          try
            let buf = Array.zeroCreate 4096
            while bad.GetStream().Read(buf, 0, buf.Length) > 0 do ()
          with :? IOException -> ()
        watch.Stop()
        Expect.isLessThan watch.Elapsed (TimeSpan.FromSeconds 5.0) "the server closes sockets whose handshake failed"
        for _ in 1 .. 5 do
          let response = getTlsWithin (TimeSpan.FromSeconds 5.0) port
          Expect.stringStarts response "HTTP/1.1 200" "the binding still serves requests"

    testCase "an SNI binding presents the certificate for the name the client asks for" <| fun _ ->
      let byName =
        dict [ "a.test", createCertificateFor "a.test"
               "b.test", createCertificateFor "b.test" ]
      let fallback = createCertificateFor "localhost"
      let names = Collections.Concurrent.ConcurrentQueue<string>()
      let select (name : string) : X509Certificate =
        names.Enqueue(if isNull name then "<none>" else name)
        match name with
        | null -> fallback :> X509Certificate
        | name when byName.ContainsKey name -> byName.[name] :> X509Certificate
        | _ -> fallback :> X509Certificate
      withTlsServer (HTTPSWithSni (CertificateSelector select)) (TimeSpan.FromSeconds 10.0) <| fun port ->
        for name in [ "a.test"; "b.test" ] do
          let subject, response = getTlsFor name port
          Expect.equal subject ("CN=" + name) (sprintf "the certificate for %s" name)
          Expect.stringStarts response "HTTP/1.1 200" (sprintf "%s is served" name)
        Expect.equal (fst (getTlsFor "unknown.test" port)) "CN=localhost" "an unknown name gets the fallback"
        Expect.equal (fst (getTlsFor "" port)) "CN=localhost" "no SNI gets the fallback"
        Expect.contains names "<none>" "the selector is told when no name was sent"

    testCase "a certificate's handshake context is built once, and a renewed certificate gets its own" <| fun _ ->
      let first = createCertificateFor "a.test"
      let context = Sockets.SslTransport.certificateContext first
      Expect.isTrue (obj.ReferenceEquals(context, Sockets.SslTransport.certificateContext first)) "reused for the same certificate"
      Expect.equal context.TargetCertificate.Thumbprint first.Thumbprint "for that certificate"
      let renewed = createCertificateFor "a.test"
      let other = Sockets.SslTransport.certificateContext renewed
      Expect.isFalse (obj.ReferenceEquals(context, other)) "a new certificate object, a new context"
      Expect.equal other.TargetCertificate.Thumbprint renewed.Thumbprint "for the renewed certificate"
  ]