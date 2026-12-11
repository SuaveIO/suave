module Suave.Globals

open System

/// Get the current DateTimeOffset in UTC format.
///
/// If you are unit-testing
/// you can set this, but as with all globals, you need to set it back afterwards
/// or you will break subsequent unit tests.
let mutable utcNow = fun () -> System.DateTimeOffset.UtcNow

/// Cached HTTP date string to avoid formatting on every request.
/// HTTP dates only change once per second, so caching provides significant benefit.
module DateCache =
  let mutable private cachedDateString = ""
  let mutable private cachedDateBytes: byte[] = [||]
  let mutable private lastSecond = 0L
  let private lockObj = obj()
  
  /// Get the current HTTP date as a formatted string.
  /// Caches the result and only updates once per second.
  let getHttpDateString() =
    let now = utcNow()
    let currentSecond = now.ToUnixTimeSeconds()
    
    if currentSecond <> lastSecond then
      lock lockObj (fun () ->
        if currentSecond <> lastSecond then
          cachedDateString <- now.ToString("R")
          cachedDateBytes <- System.Text.Encoding.ASCII.GetBytes(cachedDateString)
          lastSecond <- currentSecond
      )
    
    cachedDateString
  
  /// Get the current HTTP date as ASCII bytes.
  /// Caches the result and only updates once per second.
  let getHttpDateBytes() =
    let now = utcNow()
    let currentSecond = now.ToUnixTimeSeconds()
    
    if currentSecond <> lastSecond then
      lock lockObj (fun () ->
        if currentSecond <> lastSecond then
          cachedDateString <- now.ToString("R")
          cachedDateBytes <- System.Text.Encoding.ASCII.GetBytes(cachedDateString)
          lastSecond <- currentSecond
      )
    
    cachedDateBytes

/// Cached UTF8 encoding to avoid allocating new instances
let UTF8 = System.Text.Encoding.UTF8

/// Dedicated byte ArrayPool isolated from System.Buffers.ArrayPool.Shared.
///
/// Rationale: ArrayPool.Shared is process-wide and contended by every library
/// running in the host (the BCL itself, ASP.NET if hosted side-by-side,
/// JSON serialisers, gzip streams, …). Under high concurrency, even though
/// Shared has thread-local caches, the cross-bucket fall-through paths take
/// locks that show up in profiles. By renting Suave's per-connection buffers
/// (line buffer, header read buffer, header-name lowercase scratch) from a
/// pool we own, we keep our hot-path rentals out of that shared contention
/// surface entirely.
///
/// Tuning: ArrayPool.Create defaults are 1MB max length, 50 arrays per bucket.
/// Suave's typical rentals are 8KiB and 256B; the defaults are appropriate.
module BufferPool =
  open System.Buffers
  let pool : ArrayPool<byte> = ArrayPool<byte>.Create()

  /// Rent a byte array of at least the requested size from Suave's private pool.
  let inline rent (size: int) : byte[] = pool.Rent size

  /// Return a byte array to Suave's private pool.
  /// `clearArray = true` zeroes the contents to prevent any data bleed between connections.
  let inline returnArray (buf: byte[]) (clearArray: bool) = pool.Return(buf, clearArray)

/// StringBuilder pool for dynamic content generation
module StringBuilderPool =
  open System.Text
  open System.Collections.Concurrent
  open System.Threading
  
  let private pool = new ConcurrentBag<StringBuilder>()
  let private maxPoolSize = 50
  let private poolSize = ref 0
  let private defaultCapacity = 256
  
  /// Get a StringBuilder from the pool or create a new one
  let Get() =
    match pool.TryTake() with
    | true, sb ->
      Interlocked.Decrement(poolSize) |> ignore
      sb
    | _, _ ->
      new StringBuilder(defaultCapacity)
  
  /// Return a StringBuilder to the pool after clearing it
  let Return(sb: StringBuilder) =
    if !poolSize < maxPoolSize then
      sb.Clear() |> ignore
      // Only keep reasonably sized StringBuilders
      if sb.Capacity <= 4096 then
        pool.Add(sb)
        Interlocked.Increment(poolSize) |> ignore
      // If too large, let it be garbage collected

/// Dictionary pool for HttpContext userState
module DictionaryPool =
  open System.Collections.Generic
  open System.Collections.Concurrent
  open System.Threading
  
  let private pool = new ConcurrentBag<Dictionary<string, obj>>()
  let private maxPoolSize = 100
  let private poolSize = ref 0
  
  /// Get a Dictionary from the pool or create a new one
  let Get() =
    match pool.TryTake() with
    | true, dict ->
      Interlocked.Decrement(poolSize) |> ignore
      dict
    | _, _ ->
      new Dictionary<string, obj>()
  
  /// Return a Dictionary to the pool after clearing it
  let Return(dict: Dictionary<string, obj>) =
    if !poolSize < maxPoolSize then
      dict.Clear()
      // Only keep reasonably sized dictionaries
      if dict.Count = 0 then  // Ensure it's cleared
        pool.Add(dict)
        Interlocked.Increment(poolSize) |> ignore
      // If something went wrong with clearing, let it be garbage collected

open System.Collections.Concurrent

/// A map of compressed files. The key is a pair: the name of the file and the
/// name of the compression algorithm it was compressed with (the algorithm has
/// to be part of the key, or a file compressed for a "gzip" request would be
/// served to a client that asked for "deflate"). The value is a pair: the name
/// of the compressed file and timestamp of the original file at time of
/// compression.
let internal compressedFilesMap = new ConcurrentDictionary<struct(string * string),string * DateTime>()

open System.Reflection

/// This returns the assembly version of Suave
let SuaveVersion = Assembly.GetExecutingAssembly().GetName().Version.ToString()

/// This is the server header
let ServerHeader = "Server: Suave (https://suave.io)"

let mutable verbose = false

/// Largest total size, in bytes, of the header lines of an HTTP/1.x request
/// (or of a multipart part, or of chunked-body trailers). A request whose
/// headers are larger is answered with 431 and the connection is closed.
/// Applies to every server in the process; set it before starting the server.
/// Defaults to 64 KiB.
let mutable maxRequestHeaderBytes = 65536

/// How long an HTTP/1.x connection may stay idle, waiting for the first byte of
/// its next request (or of its first one), before the server closes it.
/// `Timeout.InfiniteTimeSpan` or zero disables it. Applies to every server in
/// the process; set it before starting the server. Defaults to 2 minutes.
let mutable keepAliveTimeout = TimeSpan.FromMinutes 2.

/// How long a client may take to send the request line and headers of an
/// HTTP/1.x request once it has started sending them. A connection that has not
/// sent the complete head by then is closed, so a client that trickles its
/// headers cannot hold a connection open. The request body is not covered.
/// `Timeout.InfiniteTimeSpan` or zero disables it. Applies to every server in
/// the process; set it before starting the server. Defaults to 30 seconds.
let mutable requestHeadTimeout = TimeSpan.FromSeconds 30.

/// How long a client may take to start sending an HTTP/1.x request body before
/// `minRequestBodyDataRate` applies; together they bound how long the body may
/// take. The allowance starts once the head has been read (and any
/// `100 Continue` sent), and a connection whose body is late is closed.
/// `Timeout.InfiniteTimeSpan` or zero disables the limit. Applies to every
/// server in the process; set it before starting the server. Defaults to 30
/// seconds.
let mutable requestBodyTimeout = TimeSpan.FromSeconds 30.

/// The slowest average rate, in bytes per second, at which an HTTP/1.x request
/// body may arrive: each byte received extends the `requestBodyTimeout`
/// allowance by 1/rate seconds, so a large upload over a slow link completes
/// while a client that trickles its body is cut off. Zero or less makes
/// `requestBodyTimeout` a limit on the whole body. Applies to every server in
/// the process; set it before starting the server. Defaults to 240.
let mutable minRequestBodyDataRate = 240

/// When true, Suave reads only the head of an HTTP/1.x request before running
/// the web parts and leaves the body on the connection until a web part asks
/// for it: `RequestBody.read next` reads it into `rawForm`, `files` and
/// `multiPartFields` as Suave does by default, then runs `next`, and `RequestBody.tryStream`
/// hands over its raw bytes. A request that matches no route, or is refused
/// before its body is needed, then costs no upload, temp files or `100
/// Continue`. A body no web part read is skipped after the response when it
/// is at most `maxUnreadRequestBodyBytes`; otherwise the connection is closed.
/// Over HTTP/2 the body has always arrived before the web parts run, and only
/// the parsing of `multipart/form-data` waits for `RequestBody.read`.
///
/// Web parts that read `rawForm`, `form`, `files` or `multiPartFields` need
/// wrapping in `RequestBody.read` in this mode. Applies to every server in the
/// process; set it before starting the server. Defaults to false.
let mutable readRequestBodiesOnDemand = false

/// With `readRequestBodiesOnDemand`, the largest request body no web part read
/// that is skipped after the response to keep the connection open. A larger
/// one, or one whose client waits for `100 Continue`, closes the connection.
/// Defaults to 64 KiB.
let mutable maxUnreadRequestBodyBytes = 65536L

/// How long Suave keeps reading, and discarding, what a client still sends
/// after answering a request without reading all of its body (a 413, or a
/// refused upload with `readRequestBodiesOnDemand`) and closing its side of
/// the connection. Closing at once would reset the connection, and a client
/// still sending could lose the response. It ends as soon as the client
/// closes, and after 64 MiB in any case. Zero or less closes at once. Applies
/// to every server in the process. Defaults to 2 seconds.
let mutable lingeringCloseTimeout = TimeSpan.FromSeconds 2.

/// The most connections a binding serves at once. While it has this many open,
/// it stops accepting, and new clients wait in the operating system's listen
/// backlog until one closes. Zero or less means no limit. Applies to every
/// binding in the process (each counts its own connections); set it before
/// starting the server. Defaults to 0, no limit.
let mutable maxConnections = 0

/// Where Suave writes its own console messages, such as the startup banner
/// and "Stopping TCP server". `None` (the default) means `Console.Out` at the
/// time of writing. Set it to `Some TextWriter.Null` to silence them, e.g. in a
/// test runner that redirects `Console.Out` and could deadlock when server
/// threads write to it.
let mutable messageWriter : IO.TextWriter option = None

/// Writes a line to `messageWriter`, or to `Console.Out` when it is unset.
let writeMessage (s : string) =
  match messageWriter with
  | Some w -> w.WriteLine s
  | None -> Console.WriteLine s

open System.Diagnostics

[<AbstractClass; Sealed>]
type Logger =

    [<Conditional("DEBUG")>]
    static member debug (s:string) : unit =
      Console.WriteLine s

    static member info (s:string) : unit =
      Console.WriteLine s


[<assembly:System.Runtime.CompilerServices.InternalsVisibleToAttribute("Suave.LibUv")>]
[<assembly:System.Runtime.CompilerServices.InternalsVisibleToAttribute("Suave.Experimental")>]
[<assembly:System.Runtime.CompilerServices.InternalsVisibleToAttribute("Suave.DotLiquid")>]
[<assembly:System.Runtime.CompilerServices.InternalsVisibleToAttribute("Suave.Razor")>]
[<assembly:System.Runtime.CompilerServices.InternalsVisibleToAttribute("Suave.Xsp")>]
[<assembly:System.Runtime.CompilerServices.InternalsVisibleToAttribute("Suave.Tests")>]

do ()
