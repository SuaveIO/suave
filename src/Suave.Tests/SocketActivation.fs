module Suave.Tests.SocketActivation

open System
open System.IO
open System.Net
open System.Net.Sockets
open System.Text
open System.Threading
open Expecto
open Suave

[<Tests>]
let tests (cfg : SuaveConfig) =
  testList "socket activation" [
    testCase "a binding uses a socket handed over, and answers a connection made before the server started" <| fun _ ->
      // The service manager's part: a socket that already listens.
      let listener = new Socket(AddressFamily.InterNetwork, SocketType.Stream, ProtocolType.Tcp)
      listener.Bind(IPEndPoint(IPAddress.Loopback, 0))
      listener.Listen 16
      let port = (listener.LocalEndPoint :?> IPEndPoint).Port
      // A client connects while no server runs: it waits in the queue.
      use client = new TcpClient()
      client.Connect(IPAddress.Loopback, port)
      let stream = client.GetStream()
      let request = Encoding.ASCII.GetBytes "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
      stream.Write(request, 0, request.Length)

      SocketActivation.add listener
      use cts = new CancellationTokenSource()
      let config =
        { cfg with
            bindings = [ HttpBinding.createSimple HTTP "127.0.0.1" port ]
            cancellationToken = cts.Token }
      // Opening its own socket on this port would fail: the port is taken.
      let listening, _ = startWebServerAsync config (Successful.OK "handed over")
      listening |> Async.RunSynchronously |> ignore
      try
        stream.ReadTimeout <- 10000
        use reader = new StreamReader(stream)
        let response = reader.ReadToEnd()
        Expect.stringStarts response "HTTP/1.1 200" "answered once the server started"
        Expect.stringContains response "handed over" "by the web part"
      finally cts.Cancel()

    testCase "listen takes nothing when the sockets were passed to another process" <| fun _ ->
      Environment.SetEnvironmentVariable("LISTEN_PID", "1")
      Environment.SetEnvironmentVariable("LISTEN_FDS", "1")
      try
        Expect.isEmpty (SocketActivation.listen ()) "not this process's"
        Expect.equal (Environment.GetEnvironmentVariable "LISTEN_FDS") "1" "left for whoever they are for"
      finally
        Environment.SetEnvironmentVariable("LISTEN_PID", null)
        Environment.SetEnvironmentVariable("LISTEN_FDS", null)
  ]