namespace Suave.Sockets

open System
open System.Net
open System.Net.Sockets
open System.Net.Security
open System.Security.Authentication
open System.Security.Cryptography.X509Certificates
open System.Threading
open System.Threading.Tasks
open System.IO
open Suave

/// A TLS transport. `certificates` gives the certificate for the server name
/// a client asks for (SNI); a transport made with one certificate always uses it.
[<AllowNullLiteral>]
type SslTransport(listenSocket: Socket, certificates: CertificateSelector, cancellationToken: CancellationToken) =

  [<DefaultValue>]
  val mutable acceptSocket: Socket
  
  [<DefaultValue>]
  val mutable sslStream: SslStream
  
  [<DefaultValue>]
  val mutable networkStream: NetworkStream

  /// The ALPN protocol negotiated during the TLS handshake. When ALPN was not
  /// used (or the client did not advertise a known protocol), this is
  /// `SslApplicationProtocol()` (i.e. its `Protocol` byte sequence is empty).
  /// Callers may inspect this after `AuthenticateAsServerAsync` completes to
  /// dispatch to an HTTP/2 reader for "h2", or fall back to HTTP/1.1 otherwise.
  [<DefaultValue>]
  val mutable negotiatedApplicationProtocol: SslApplicationProtocol

  let socketLock = obj()
  let readCompletion =
    ReceiveCompletion(function
      | :? IOException as ex -> Error.ConnectionError($"SSL read error: {ex.Message}")
      | :? SocketException as ex -> Error.SocketError(ex.SocketErrorCode)
      | :? ObjectDisposedException -> Error.ConnectionError("SSL stream has been disposed")
      | ex -> Error.ConnectionError($"Unexpected SSL read error: {ex.Message}"))

  /// ALPN protocols advertised by the server, in preference order: HTTP/2 first,
  /// then HTTP/1.1. RFC 7301 / RFC 7540 §3.3.
  static let alpnProtocols =
    ResizeArray<SslApplicationProtocol>(
      [| SslApplicationProtocol.Http2; SslApplicationProtocol.Http11 |])

  /// ALPN protocols advertised when HTTP/2 is disabled: HTTP/1.1 only.
  static let alpnProtocolsHttp11Only =
    ResizeArray<SslApplicationProtocol>([| SslApplicationProtocol.Http11 |])

  /// The handshake options common to every binding; the certificate is set by the caller.
  static let baseOptions (checkCertificateRevocation: bool) (http2Enabled: bool) =
    let opts = SslServerAuthenticationOptions()
    opts.ClientCertificateRequired <- false
    opts.EnabledSslProtocols <- SslProtocols.Tls12 ||| SslProtocols.Tls13
    opts.CertificateRevocationCheckMode <-
      if checkCertificateRevocation then X509RevocationMode.Online
      else X509RevocationMode.NoCheck
    opts.ApplicationProtocols <-
      if http2Enabled then alpnProtocols else alpnProtocolsHttp11Only
    opts

  /// One certificate context per certificate. Without a context SslStream
  /// builds one, certificate chain included, on every handshake: most of the
  /// CPU a new TLS connection costs. Keyed by the certificate object, so a
  /// renewed certificate (a new object) gets its own context, and a context
  /// goes away with its certificate.
  static let contexts =
    System.Runtime.CompilerServices.ConditionalWeakTable<X509Certificate, SslStreamCertificateContext>()

  /// A TLS transport that always presents `certificate`.
  new(listenSocket: Socket, certificate: X509Certificate, cancellationToken: CancellationToken) =
    SslTransport(listenSocket, CertificateSelector(fun _ -> certificate), cancellationToken)

  /// Build the server authentication options used for every TLS handshake on
  /// this transport. Centralised so the handshake in `Tcp.prepareConnection`
  /// and `SslTransport.accept` stay in sync.
  static member buildServerAuthenticationOptions
      (certificate: X509Certificate, checkCertificateRevocation: bool) =
    SslTransport.buildServerAuthenticationOptions(
      certificate, checkCertificateRevocation, http2Enabled = true)

  /// As above; when `http2Enabled` is false only `http/1.1` is offered via
  /// ALPN, so clients never negotiate HTTP/2 on this connection.
  static member buildServerAuthenticationOptions
      (certificate: X509Certificate, checkCertificateRevocation: bool, http2Enabled: bool) =
    let opts = baseOptions checkCertificateRevocation http2Enabled
    opts.ServerCertificateContext <- SslTransport.certificateContext certificate
    opts

  /// As above, choosing the certificate during each handshake from the server
  /// name the client sent (SNI). Each handshake builds the certificate's
  /// context again: `serverOptionsSelection` avoids that.
  static member buildServerAuthenticationOptions
      (certificates: CertificateSelector, checkCertificateRevocation: bool, http2Enabled: bool) =
    let opts = baseOptions checkCertificateRevocation http2Enabled
    opts.ServerCertificateSelectionCallback <-
      ServerCertificateSelectionCallback(fun _ serverName ->
        certificates.Select(if String.IsNullOrEmpty serverName then null else serverName))
    opts

  /// The context SslStream presents `certificate` with, built once per
  /// certificate (its chain is built then, fetching missing intermediates if
  /// needed) and reused by every handshake after.
  static member certificateContext (certificate: X509Certificate) : SslStreamCertificateContext =
    contexts.GetValue(certificate, fun c ->
      let c2 = match c with :? X509Certificate2 as c2 -> c2 | _ -> new X509Certificate2(c)
      SslStreamCertificateContext.Create(c2, null))

  /// Handshake options chosen from the server name the client sent (SNI),
  /// with the chosen certificate's cached context. Pass it to
  /// `SslStream.AuthenticateAsServerAsync(ServerOptionsSelectionCallback, ...)`.
  static member serverOptionsSelection
      (certificates: CertificateSelector, checkCertificateRevocation: bool, http2Enabled: bool) =
    ServerOptionsSelectionCallback(fun _ hello _ _ ->
      let opts = baseOptions checkCertificateRevocation http2Enabled
      match certificates.Select(if String.IsNullOrEmpty hello.ServerName then null else hello.ServerName) with
      | null -> () // no certificate: the handshake fails, as before
      | certificate -> opts.ServerCertificateContext <- SslTransport.certificateContext certificate
      ValueTask<SslServerAuthenticationOptions>(opts))

  let shutdownSocket (acceptSocket: Socket) =
    if acceptSocket <> null then
      try
        try
          // Graceful close: see TcpTransport.shutdownSocket for the
          // rationale. Drain any unread bytes left in the recv buffer so
          // `close(2)` does not RST and discard a final GOAWAY/Alert.
          try acceptSocket.Shutdown(SocketShutdown.Send) with _ -> ()
          let buf : byte[] = Array.zeroCreate 1024
          let mutable draining = acceptSocket.Available > 0
          while draining do
            try
              let n = acceptSocket.Receive(buf, 0, min buf.Length acceptSocket.Available, SocketFlags.None)
              draining <- n > 0 && acceptSocket.Available > 0
            with _ -> draining <- false
          try acceptSocket.Shutdown(SocketShutdown.Receive) with _ -> ()
        with
          | :? SocketException ->
            try acceptSocket.Shutdown(SocketShutdown.Both) with _ -> ()
          | :? ObjectDisposedException -> () // Socket already disposed
      finally
        try
          acceptSocket.Dispose()
        with
          | :? ObjectDisposedException -> () // Already disposed, ignore

  let remoteBinding (socket: Socket): SocketBinding =
    let rep = socket.RemoteEndPoint :?> IPEndPoint
    { ip = rep.Address; port = uint16 rep.Port }

  member this.accept() =
    task {
      try
        let! socket = listenSocket.AcceptAsync(cancellationToken)
        this.acceptSocket <- socket
        socket.ReceiveTimeout <- 60000  // Receive timeout
        socket.SendTimeout <- 60000     // Send timeout
        this.networkStream <- new NetworkStream(socket, true)
        this.sslStream <- new SslStream(this.networkStream, false)

        // Perform SSL handshake (with ALPN advertising h2, http/1.1).
        let select =
          SslTransport.serverOptionsSelection(
            certificates, checkCertificateRevocation = true, http2Enabled = true)
        do! this.sslStream.AuthenticateAsServerAsync(select, null, cancellationToken)
        this.negotiatedApplicationProtocol <- this.sslStream.NegotiatedApplicationProtocol
        
        return Ok(remoteBinding socket)
      with
        | :? AuthenticationException as ex ->
          return Result.Error(ConnectionError($"SSL authentication failed: {ex.Message}"))
        | :? IOException as ex ->
          return Result.Error(ConnectionError($"SSL IO error: {ex.Message}"))
        | ex ->
          return Result.Error(ConnectionError($"SSL error: {ex.Message}"))
    }

  member this.readInternal(buf: ByteSegment) =
    let stream = lock socketLock (fun () -> this.sslStream)
    if stream = null then
      raise (ObjectDisposedException("SSL stream has been disposed"))
    // No cancellation token, as for TcpTransport: `ConnectionFacade.accept` shuts the
    // connection down on server shutdown, which ends a pending read.
    stream.ReadAsync(buf, CancellationToken.None)

  member this.writeInternal(buf: ByteSegment) =
    let stream = lock socketLock (fun () -> this.sslStream)
    if stream = null then
      raise (ObjectDisposedException("SSL stream has been disposed"))
    stream.WriteAsync(buf, cancellationToken)

  member this.shutdown() =
    lock socketLock (fun () ->
      // The socket first: disposing the streams closes it at once, which
      // skips the graceful close (and can reset the connection, losing a
      // close_notify still on its way).
      let socket = this.acceptSocket
      if socket <> null then
        this.acceptSocket <- null
        shutdownSocket socket

      if this.sslStream <> null then
        try
          this.sslStream.Dispose()
          this.sslStream <- null
        with _ -> ()
      
      if this.networkStream <> null then
        try
          this.networkStream.Dispose()
          this.networkStream <- null
        with _ -> ()
    )

  interface ITransport with
    member this.read (buf : Memory<byte>) : SocketOp<int> =
      // Use ValueTask directly for zero-allocation when synchronous
      let vt = this.readInternal buf
      let mutable pending = Unchecked.defaultof<SocketOp<int>>
      if vt.IsCompletedSuccessfully then
        // Synchronous completion - zero allocations!
        ValueTask<Result<int,Error>>(Ok vt.Result)
      elif readCompletion.TryStart(vt, &pending) then
        // Async path - complete through the reusable source, also without allocating
        pending
      else
        // Overlapping read (not done by Suave itself) - wrap in task
        ValueTask<Result<int,Error>>(
          task {
            try
              let! bytesRead = vt
              return Ok bytesRead
            with
            | :? IOException as ex ->
              return Result.Error(Error.ConnectionError($"SSL read error: {ex.Message}"))
            | :? SocketException as ex ->
              return Result.Error(Error.SocketError(ex.SocketErrorCode))
            | :? ObjectDisposedException ->
              return Result.Error(Error.ConnectionError("SSL stream has been disposed"))
            | ex ->
              return Result.Error(Error.ConnectionError($"Unexpected SSL read error: {ex.Message}"))
          })

    member this.write (buf : Memory<byte>) : SocketOp<unit> =
      // Use ValueTask directly for zero-allocation when synchronous. A write on a
      // socket that is already shut down throws; report it as an Error like any
      // other failed write.
      let vt =
        try this.writeInternal buf
        with ex -> ValueTask(Task.FromException ex)
      if vt.IsCompletedSuccessfully then
        // Synchronous completion - zero allocations!
        ValueTask<Result<unit,Error>>(Ok())
      else
        // Async path - wrap in task
        ValueTask<Result<unit,Error>>(
          task {
            try
              do! vt
              return Ok()
            with
            | :? IOException as ex ->
              return Result.Error(Error.ConnectionError($"SSL write error: {ex.Message}"))
            | :? SocketException as ex ->
              return Result.Error(Error.SocketError(ex.SocketErrorCode))
            | :? ObjectDisposedException ->
              return Result.Error(Error.ConnectionError("SSL stream has been disposed"))
            | ex ->
              return Result.Error(Error.ConnectionError($"Unexpected SSL write error: {ex.Message}"))
          })

    member this.shutdown() =
      this.shutdown()

    member this.flush () : SocketOp<unit> =
      let stream = lock socketLock (fun () -> this.sslStream)
      if stream = null then
        ValueTask<Result<unit,Error>>(Ok())
      else
        ValueTask<Result<unit,Error>>(
          task {
            try
              do! stream.FlushAsync(cancellationToken)
              return Ok()
            with
            | :? IOException as ex ->
              return Result.Error(Error.ConnectionError($"SSL flush error: {ex.Message}"))
            | :? SocketException as ex ->
              return Result.Error(Error.SocketError(ex.SocketErrorCode))
            | :? ObjectDisposedException ->
              return Result.Error(Error.ConnectionError("SSL stream has been disposed"))
            | ex ->
              return Result.Error(Error.ConnectionError($"Unexpected SSL flush error: {ex.Message}"))
          })
