namespace Suave

open System

/// The core configuration of suave. See also Suave.Web.default_config which
/// you can use to bootstrap the configuration:
/// <code>{ default_config with bindings = [ ... ] }</code>
type SuaveConfig =
  { /// The bindings for the web server to launch with
    bindings                : HttpBinding list

    /// A server-key to use for cryptographic operations. When generated it
    /// should be completely random; you can share this key between load-balanced
    /// servers if you want to have them cryptographically verify similarly.
    serverKey              : byte []

    /// An error handler to use for handling exceptions that are
    /// are thrown from the web parts
    errorHandler           : ErrorHandler

    /// Timeout to wait for the socket bind to finish
    listenTimeout          : TimeSpan

    /// A cancellation token for the web server. Signalling this token
    /// means that the web server shuts down
    cancellationToken      : Threading.CancellationToken

    /// buffer size for socket operations
    bufferSize             : int

    /// max number of concurrent socket operations
    maxOps                 : int

    /// MIME types
    mimeTypesMap          : MimeTypesMap

    /// Home or root directory
    homeFolder             : string option

    /// Folder for temporary compressed files
    compressedFilesFolder : string option

    /// The cookie serialiser to use for converting the data you save in cookies
    /// from your application into a byte array.
    cookieSerialiser      : CookieSerialiser

    /// Make this true, if you want Suave not to display its server header in
    /// every response. Defaults to false.
    hideHeader            : bool

    /// Make this true, if you want Suave not to print the "Smooth! Suave ...
    /// listener started" message to the console when the server starts listening.
    /// Defaults to false.
    hideStartupMessage    : bool

    /// Maximun upload size in bytes
    maxContentLength      : int

    /// Enable background connection health monitoring
    healthCheckEnabled    : bool

    /// Interval for connection health checks in milliseconds
    healthCheckIntervalMs : int

    /// Maximum age, in seconds, of an active HTTP/1.x connection before the
    /// health checker closes it, whatever it is doing (a long download
    /// included). 0 or less disables it, the default: idle and slow clients
    /// are closed by `Globals.keepAliveTimeout`, `requestHeadTimeout` and
    /// `requestBodyTimeout` instead.
    maxConnectionAgeSeconds : int

    /// Optional sink factory for streaming multipart file parts without a temp file.
    /// When <c>None</c> (the default), each file part is buffered to a temporary file
    /// on disk, matching the pre-existing behaviour.
    filePartSink : FilePartSink option

    /// Number of independent accept loops (and listening sockets) per binding.
    /// <list type="bullet">
    /// <item><description><c>1</c> (default): single acceptor, historical behaviour.</description></item>
    /// <item><description><c>0</c>: auto. On platforms with kernel <c>SO_REUSEPORT</c>
    /// (Linux 3.9+, macOS/BSD), use <c>min(Environment.ProcessorCount, 16)</c> acceptors;
    /// on platforms without it (e.g. Windows), fall back to a single acceptor.</description></item>
    /// <item><description><c>&gt;1</c>: explicit count. Requires <c>SO_REUSEPORT</c>; falls back
    /// to 1 on platforms that don't support it.</description></item>
    /// </list>
    /// Multiple acceptors let the kernel load-balance incoming connections across
    /// independent accept threads, removing the single-listener accept bottleneck
    /// on many-core machines.
    acceptorCount : int

    /// Serve HTTP/2 in addition to HTTP/1.x. When true (the default) the
    /// server advertises <c>h2</c> via TLS ALPN on HTTPS bindings and accepts
    /// cleartext HTTP/2 (h2c upgrade and prior knowledge) on HTTP bindings.
    /// Set to false to serve every connection as HTTP/1.x.
    http2Enabled : bool
    /// Largest WebSocket frame payload, in bytes, a client may send. A frame
    /// announcing a larger payload is answered with a Close frame carrying
    /// code 1009 (message too big) and the connection is dropped, before any
    /// buffer is allocated for it. Defaults to 16 MiB.
    webSocketMaxFrameSize : int }

  member x.withBindings(v)              = { x with bindings = v }
  member x.withServerKey(v)             = { x with serverKey = v }
  member x.withErrorHandler(v)          = { x with errorHandler = v }
  member x.withListenTimeout(v)         = { x with listenTimeout = v }
  member x.withCancellationToken(v)     = { x with cancellationToken = v }
  member x.withBufferSize(v)            = { x with bufferSize = v }
  member x.withMaxOps(v)                = { x with maxOps = v }
  member x.withMimeTypesMap(v)          = { x with mimeTypesMap = v }
  member x.withHomeFolder(v)            = { x with homeFolder = v }
  member x.withCompressedFilesFolder(v) = { x with compressedFilesFolder = v }
  member x.withHiddenHeader(v)          = { x with hideHeader = v }
  member x.withHideStartupMessage(v)    = { x with hideStartupMessage = v }
  member x.withMaxContentLength(v)      = { x with maxContentLength = v }
  member x.withHealthCheckEnabled(v)    = { x with healthCheckEnabled = v }
  member x.withHealthCheckIntervalMs(v) = { x with healthCheckIntervalMs = v }
  member x.withMaxConnectionAgeSeconds(v) = { x with maxConnectionAgeSeconds = v }
  member x.withFilePartSink(v)          = { x with filePartSink = v }
  member x.withAcceptorCount(v)         = { x with acceptorCount = v }
  member x.withHttp2Enabled(v)          = { x with http2Enabled = v }
  member x.withWebSocketMaxFrameSize(v) = { x with webSocketMaxFrameSize = v }


[<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
module SuaveConfig =

  /// Convert the Suave configuration to a runtime that the web server understands.
  /// You will normally not have to use this function as a consumer from the
  /// library, but it may be useful for unit testing with the HttpRuntime record.
  let toRuntime config contentFolder compressionFolder =
    let createRuntime =
      HttpRuntime.create config.serverKey
                         config.errorHandler
                         config.mimeTypesMap
                         contentFolder
                         compressionFolder
                         config.cookieSerialiser
                         config.hideHeader
                         config.hideStartupMessage
                         config.maxContentLength
    fun binding ->
      { createRuntime binding with
          filePartSink = config.filePartSink
          http2Enabled = config.http2Enabled
          webSocketMaxFrameSize = config.webSocketMaxFrameSize }

  /// Finds an endpoint that is configured from the given configuration. Throws
  /// an exception if the configuration has no bindings. Useful if you make
  /// the suave configuration parametised, because it is then enough for your
  /// software to find a valid endpoint to make HTTP/ES/WebSocket requests to.
  let firstBinding (cfg : SuaveConfig) =
    match cfg.bindings with
    | [] ->
      failwith "No bindings found for SuaveConfig."

    | b :: _ ->
      b

  /// Construct a `System.Uri` from the first binding available in Suave, by
  /// giving a path and a uri.
  let firstBindingUri (cfg : SuaveConfig) path query =
    let binding = firstBinding cfg
    binding.uri path query
