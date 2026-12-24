## New in v4.5.3 (Released 2026-12-24)
* **Behaviour change:** in a `multipart/form-data` body, an empty file that has a file name is now an `HttpUpload` (or reaches `filePartSink`'s `onSuccess`) instead of being dropped. A file input left empty, which browsers send as `filename=""` with no content, still gives none. Code that takes an entry in `request.files` to mean the file has content must check its size
* **Behaviour change:** a multipart part with a file name but no Content-Type is now an `HttpUpload` with `mimeType` `text/plain`, the default RFC 7578 §4.4 gives it. It used to become a text field in `multiPartFields`, losing its file name. A part that only has `filename*` is an upload too; over HTTP/1.1 with a Content-Length it was a field. The same goes for parts of a nested `multipart/mixed`
* Malformed `multipart/form-data` bodies with a Content-Length are answered with 400, as chunked ones were, not 413: a boundary that is missing, invalid or not in the body, or a delimiter followed by something else. A preamble before the first delimiter is ignored, and a body that is only the closing delimiter (a form with no fields) is accepted, both as in a chunked body
* Fix a multipart body that ends where the parser expects more (an empty body, or one that ends right after a delimiter or inside a part's headers) getting no answer: Suave waited for input past the Content-Length until the client gave up or `Globals.requestBodyTimeout` closed the connection. It is answered with 400 at once
* Uploads written to temp files are much faster on ext4, and no longer starve other connections. The temp file was opened with `FileMode.Truncate`, which makes ext4 write it to disk as soon as it is closed, so deleting it after the response waited for the disk and blocked a thread pool thread. In a local benchmark on 4 cores (256 KiB files, 64 connections, 1.9k and 0.45k requests per second for text and random content, with timeouts) throughput rose to about 9k for both, without timeouts

## New in v4.5.2 (Released 2026-12-22)
* Fix the Suave dependency of the Suave.DotLiquid and Suave.Json packages. Their 4.x releases still declared `Suave (>= 3.2.0 && < 4.0.0)`, so restoring them with Suave 4 warned NU1608, and a project without its own Suave reference got Suave 3. Each now depends on the Suave version released with it, up to (not including) 5.0

## New in v4.5.1 (Released 2026-12-17)
* Suave builds with the .NET 11 SDK. Its F# compiler refused a `RequireQualifiedAccess` attribute that `HttpMethod` had in `Http.fs` but not in `Http.fsi` (FS3888). The signature always took precedence, so the attribute had no effect outside that file; it is removed, and `HttpMethod` is unchanged for users
* Fix form and query field names not being percent-decoded: only values were. A form field sent as `line_items%5B0%5D%5Bquantity%5D=1` (how .NET's `FormUrlEncodedContent` sends `line_items[0][quantity]`) appeared in `request.form` under its encoded name, and `+` in a name stayed a `+`. `request.form`, `request.query` and the helpers built on them (`formData`, `queryParam`, `queryFlag` and others) now use decoded names. This changes behaviour: code that looked fields up by their encoded names must use the decoded ones

## New in v4.5.0 (Released 2026-12-14)
* New HTTPS connections cost less CPU. Each TLS handshake used to rebuild the certificate's context, and with it the certificate chain; `HTTPS` and `HTTPSWithSni` bindings now build it once per certificate and reuse it. A `CertificateSelector` that returns a new certificate object (a renewal) gets a new context. In a local benchmark of one new connection per request, server CPU per connection fell by about 40%. New `SslTransport.certificateContext` and `SslTransport.serverOptionsSelection` expose the same for custom TLS setups
* New `Proxy.proxyWithClient`: `proxyWith`, sending through the caller's `HttpClient` instead of Suave's shared one. A `SocketsHttpHandler` with `MaxConnectionsPerServer`, for example, caps the connections to each upstream, so a burst of requests waits for a pooled connection instead of opening one each (which overflows an upstream with a short listen queue). `proxyWith` and `ProxyOptions` are unchanged

## New in v4.4.0 (Released 2026-12-13)
* New `Suave.SocketActivation` module, for systemd socket activation. `SocketActivation.listen ()` takes the listening sockets systemd passed (`LISTEN_PID`, `LISTEN_FDS`), and a binding whose address and port match one uses it instead of opening its own. systemd keeps the ports open while the server restarts, so connections made in the meantime wait in the queue and are answered once it is back, instead of being refused. The variables are removed and the sockets marked close-on-exec, so child processes inherit neither. A binding on a socket from systemd runs one acceptor. `SocketActivation.add` hands over a listening socket opened some other way. See "Socket Activation (systemd)" on the Binding & Configuration docs page

## New in v4.3.0 (Released 2026-12-12)
* New `HTTPSWithSni` binding scheme: one HTTPS binding serves many host names, each with its own certificate. During each TLS handshake a `CertificateSelector` gets the host name the client sent (SNI), or `null` when it sent none, and returns the certificate to present. `HTTPS` with one certificate is unchanged. A `match` on `Protocol` that lists every case now needs one for `HTTPSWithSni`; F# warns where one is missing. See "One binding, many host names" on the Binding & Configuration docs page

## New in v4.2.0 (Released 2026-12-12)
* New `Cookie.absoluteLifetime` (off by default): the longest a sealed cookie (`Authentication.authenticate`, `State.CookieStateStore.stateful`) stays valid after the session began, however active. Each request re-seals the cookie with a later expiry, so `MaxAge` and `Cookie.sessionLifetime` are idle timeouts, and a copied cookie that keeps being used never expired. The time the session began is sealed in the cookie, so the limit survives restarts and needs no server-side storage. Lowering it applies to cookies already issued, and a cookie issued before it was set counts from its next use. With it set, cookies are written in a new sealed format (version 3) that earlier versions cannot read; `Crypto.unseal` opens both. Unset, cookies are written exactly as before. This limits how long a stolen cookie works, but signing out still cannot revoke one; the sessions docs page describes keeping sessions on the server for that
* Fix a request to a `FastCgi.spawn` pool failing with 502 right after a worker died, outside Windows. The pool supervises each worker through a small `sh` wrapper, which outlives the worker by a few milliseconds; a refused connection in that window counted as a failure, and with one worker the request failed at once instead of waiting for the restart. Once every worker has been tried, refused connections are now tried again 50 ms apart for about a second (nothing has been sent, so this is safe)

## New in v4.1.1 (Released 2026-12-11)
* A response after which Suave closes the connection says so with `Connection: close` (RFC 9112 §9.6): the error responses to malformed or oversized requests (400, 411, 413, 431, 501), and with `Globals.readRequestBodiesOnDemand`, a response that leaves a body Suave cannot skip. A client could otherwise send its next request on a connection that was closing
* An HTTPS connection that ends normally ends with a TLS `close_notify` (RFC 8446 §6.1), so a client can tell a complete response from a cut connection. The TLS transport also closes its socket gracefully: disposing its streams first closed it at once

## New in v4.1.0 (Released 2026-12-11)
* Fix a client that is still sending a request body losing the response to it. When Suave answers without reading the whole body (a 413 or 400, or a refused upload with `Globals.readRequestBodiesOnDemand`) and closes the connection, it now closes its own side first and keeps discarding what arrives until the client closes, for at most `Globals.lingeringCloseTimeout` (2 seconds). Closing at once reset the connection. Over HTTPS the response also ends with a TLS `close_notify` in this case
* New `Globals.readRequestBodiesOnDemand` (off by default): Suave reads only the head of an HTTP/1.x request before the web parts run and leaves the body on the connection until a web part asks for it. `RequestBody.read next` reads it into `rawForm`, `files` and `multiPartFields` as before, then runs `next` (a malformed body gets 400, an oversized one 413); `RequestBody.tryStream` hands over its raw bytes as a stream. A request that matches no route, or is refused before its body is needed, then costs no upload, temp files or `100 Continue`, which is only sent once the body is read. A body nobody read is skipped after the response when it is at most `Globals.maxUnreadRequestBodyBytes` (64 KiB); otherwise the connection is closed. Chunked `multipart/form-data` bodies, refused with 411 by default, are accepted in this mode. Over HTTP/2 the body arrives before the web parts run, and only multipart parsing waits for `RequestBody.read`. `FastCgi` and `Proxy` stream a pending body as the client sent it, so uploads reach PHP or the upstream untouched (no rebuilt multipart body, and `Proxy` forwards multipart bodies at all)
* New `Suave.FastCgi` module: `fastCgi endpoint documentRoot` and `fastCgiWith options` run requests in a FastCGI application such as PHP-FPM, over TCP or a Unix socket, as nginx's `fastcgi_pass` does. The script is the request path's first segment ending in `.php` (with PATH_INFO for what follows), or one front controller for every request (`script = Some "/index.php"`). A request without an existing script falls through to the next WebPart, so scripts and static files can be served together. Responses are streamed. Over HTTP/1.1 a `multipart/form-data` body, which Suave parses before the WebPart runs, is rebuilt from its fields and files, so file uploads reach the application. `Proxy` headers (httpoxy) and headers with underscores in their names are not passed on, and paths with dot segments never reach the application. FastCGI applications can listen on TCP, a Unix socket or a named pipe (`NamedPipeEndPoint`). `FastCgi.spawn` starts and supervises the worker processes itself, as IIS does, which is also how to run `php-cgi.exe` on Windows: requests go to the least busy worker, a worker that exits is restarted with a growing delay, and one that has served `maxRequests` is replaced once idle. The workers stop with Suave's process, even when it is killed (a job object on Windows, a `sh` wrapper elsewhere). See the FastCGI docs page

## New in v4.0.1 (Released 2026-12-09)
* Fix HTTP/2 uploads stalling on a long-lived connection: data that counted against the client's connection flow-control window was not all given back. Padding was never credited, nor were a DATA frame refused with 413, DATA on a stream that is already half-closed, and other discarded data, so once about 64 KiB of these had gone through, the client could send no more DATA on the connection. The whole frame payload now counts and is credited back (RFC 9113 §6.9.1)
* HTTP/2 receive windows are enforced: DATA beyond the connection window closes the connection with FLOW_CONTROL_ERROR, and beyond a stream's window resets the stream with FLOW_CONTROL_ERROR. Windows are replenished with one WINDOW_UPDATE once half is used, instead of two WINDOW_UPDATE frames for every DATA frame
* HTTP/2 request handlers are cancelled once their response can no longer be delivered: when the client resets the stream (RST_STREAM), when Suave resets it, when the connection ends, and when the server stops. A handler sees this through `Async.CancellationToken`; it used to run to completion and have its response discarded. A handler that does not observe the token still runs to the end, and its stream still counts against `Http2.maxConcurrentStreams` until it returns. A stream reset before its handler has started no longer runs the handler at all

## New in v4.0.0 (Released 2026-12-08)
* **Breaking change:** responses built by web parts (`Bytes` content, e.g. `OK`) are no longer compressed by default. Opt a response in with the new `Writers.compress`, or set `Compression.compressDynamicResponses <- true` to compress every compressible response as before. Compressing a response that holds a secret (a CSRF token, session data) next to text the client chose lets an attacker who sees the encrypted response sizes recover the secret (BREACH). Files served by `Files`/`browse` are still compressed according to the MIME type map. The compression section of the configuration docs explains the attack and replaces an example that set `Content-Encoding: gzip` on an uncompressed body
* **Breaking change:** Suave's session and auth cookies use a new sealed format, and **every existing cookie stops working**: users are logged out once (`authenticateWithLogin` redirects them to the login page, `authenticated` issues a new session, `stateful` starts an empty state). The new format, `Crypto.seal`/`Crypto.unseal`:
  * derives separate AES-256 and HMAC-SHA256 keys from the server key with HKDF, instead of using the server key for both;
  * binds each value to its cookie's name, so the value of one cookie (`st`) is no longer accepted as another (`auth`);
  * seals an expiry inside the value, checked on every read: the cookie's `MaxAge`, or for browser-session cookies `Cookie.sessionLifetime` (default 1 day). A copied or stolen value used to work for ever, even after the cookie had expired or the user had logged out; it now stops working at that expiry. Each request through `cookieState` (`authenticate`, `stateful`) seals the cookie again, so the expiry slides while the session is in use (`Cookie.refreshCookies` still re-sends the value as is);
  * no longer compresses the data before encrypting it, which could leak data an attacker partly controls through the cookie's length.

  Logging out still cannot revoke a copy made before it; keep `MaxAge` and `sessionLifetime` short, or keep server-side session state, when that matters. `Crypto.secretbox`/`secretboxOpen` are unchanged for code that uses them directly. `Crypto.SecretboxDecryptionError` has a new case, `ExpiredMessage`
* Fix the HTTP/2 HPACK dynamic table: entries are evicted to keep the table within its size, on the decoding side too (RFC 7541 §4.4). The decoder never evicted and the encoder compared the size with the number of slots, so once a connection had carried enough headers the decoder's table no longer matched the client's and later requests decoded with the wrong headers. A dynamic table size update from the client is applied (it was ignored), and an entry larger than the table empties it
* Fix HTTP/2 requests with a Huffman-coded header longer than 4 KiB (a large cookie) failing the whole connection with COMPRESSION_ERROR: Huffman strings were decoded into a fixed 4 KiB buffer
* An HTTP/2 SETTINGS frame updates only the settings it carries (RFC 9113 §6.5.3); each frame used to reset the settings it did not list to their defaults
* Malformed HTTP/2 frames get the error code RFC 9113 gives them instead of INTERNAL_ERROR: padding as long as the payload, or a HEADERS frame too short for its priority block, is a PROTOCOL_ERROR, and a GOAWAY shorter than 8 bytes a FRAME_SIZE_ERROR
* HTTP/2 response headers larger than the client's `SETTINGS_MAX_FRAME_SIZE` are sent as a HEADERS frame followed by CONTINUATION frames; they went out as one oversized frame, which clients reject. Responses to HEAD, and 1xx, 204 and 304 responses, are sent without a body over HTTP/2
* `multipart/form-data` request bodies are parsed over HTTP/2 too: `request.files` and `request.multiPartFields` are filled as over HTTP/1.1 (files go to temp files, or to `filePartSink`, and temp files are deleted once the response is written). They were always empty; the raw body is still in `request.rawForm`
* Security: a corrupt session or state cookie no longer answers every request that carries it with 500. A value that is not valid cookie encoding, or is shorter than its HMAC (which made `Crypto.secretboxOpen` throw), is now treated like any cookie that fails to decrypt
* **Behaviour change:** `Authentication.authenticateWithLogin` redirects to the login page, clearing the cookie, when the auth cookie cannot be read (corrupt, or sealed with another server key); it answered 400 with the decryption error in the body. Its cookie is now `Secure` when the request arrived over HTTPS (it was never Secure); behind a TLS-terminating proxy use `authenticate` with `secure = true`. `HttpContext.sessionId` returns `None` for data that is not an auth session instead of throwing
* **Behaviour change:** `State.CookieStateStore.stateful` starts an empty state when the state cookie cannot be read, as when there is none; it answered 400 with the decryption error in the body
* **Behaviour change:** response compression only applies to compressible content: `text/*`, JSON, XML, JavaScript, `+json`/`+xml` types and WebAssembly (a response without a Content-Type is Suave's default `text/html`). Images, audio, video, archives and fonts are sent as they are, and so is a response that already has a `Content-Encoding`; both used to be gzipped. `Compression.isCompressibleContentType` is the rule
* Security: a compressible response carries `Vary: Accept-Encoding` (unless its own `Vary` covers it), also when this client gets it uncompressed, so a shared cache cannot hand the gzipped body to a client that did not ask for it, or the plain body to every client
* `Accept-Encoding` q-values are honoured (RFC 9110 §12.5.3): `gzip;q=0` means no gzip, and gzip or deflate is chosen by the higher q-value (gzip on a tie); `*` stands for a coding not named. The first listed coding used to win whatever its q-value
* **Behaviour change:** `RateLimit.defaultKeyExtractor` and `trustedProxyKeyExtractor` key IPv6 clients by their /64 prefix (`RateLimit.addressKey`), the block a single subscriber is usually given; keyed per address, such a client could take a fresh limit for each of its addresses
* Security: `RateLimit.trustedProxyKeyExtractor` parses forwarded addresses with a port (`203.0.113.9:5678`, `[2001:db8::1]:443`) and stops at an entry it cannot parse, keying by the connection. Such an entry used to be skipped, so an address the client had written further left in `X-Forwarded-For` became its key
* Security: rate limiter memory is bounded. Entries are dropped once they are equivalent to new ones (a window, or a full bucket refill), swept every minute instead of kept for an hour, and one `rateLimit` WebPart tracks at most `RateLimit.maxTrackedKeys` keys (default 100,000): past it, new keys share one limit until expired entries make room
* Security: HTTP/1.1 request framing is strict, so a front proxy and Suave cannot read the same bytes as different requests (request smuggling). `Transfer-Encoding: chunked` request bodies are now decoded into `rawForm` (chunk extensions and trailers are discarded, the decoded size is bounded by `maxContentLength`); they used to be ignored, and their bytes were parsed as the next request on the connection. A request carrying both `Transfer-Encoding` and `Content-Length`, `Transfer-Encoding` in an HTTP/1.0 request, a malformed chunk, or a `Content-Length` that is not plain digits (`+5`, `-1`, `5x`) or whose repeated values differ is answered with 400 and the connection is closed (a malformed value used to close the connection without a response, and repeated values used the first one). A `Transfer-Encoding` other than `chunked` gets 501, and a chunked `multipart/form-data` body gets 411
* Security: `multipart/form-data` bodies are read within their `Content-Length`. The parser read up to delimiters wherever they were, so a request declaring a small length could stream an unbounded file or field to the server, or run into the next request; such a body is now answered with 400. Whatever follows the closing delimiter within the body (an epilogue, or no CRLF at all) is skipped
* Security: the header lines of a request (and of a multipart part, and chunked trailers) are limited to `Globals.maxRequestHeaderBytes` in total (default 64 KiB) and answered with `431 Request Header Fields Too Large` beyond it; a client could send header lines without end. A header line longer than the 8 KiB line buffer also gets 431 instead of 414
* Security: idle and slow HTTP/1.x connections are closed. A connection waiting for its next (or first) request is closed after `Globals.keepAliveTimeout` (default 2 minutes), and one that has started sending a request head must finish it within `Globals.requestHeadTimeout` (default 30 seconds); there was no limit, so silent or trickling clients could hold connections open indefinitely. Request bodies and connections switched to WebSocket or HTTP/2 are not affected. Both apply to every server in the process; set them before starting the server, and use `Timeout.InfiniteTimeSpan` to disable one
* Security: `Proxy.proxy` only forwards a request whose target is a path (starts with `/`). The target was appended to the upstream's address as given, so `GET @evil.example/x` was forwarded to `http://backend@evil.example/x`, a host the server chose for the client. A target that is not a path, or that contains a backslash (raw or `%5C`, which `Uri` and some upstreams treat as `/`) or a `#`, is answered with 400, and the URI built from it must still name the upstream's host and lie under its path
* Security: a response header whose name is not a token, or whose value or the status reason phrase contains CR, LF or NUL, is no longer written: a value built from request data could end its line and add headers, or a whole second response. The response is replaced by the configured `errorHandler`'s answer to an `ArgumentException` that names the header (`defaultErrorHandler` answers 500), or by a bare 500 when that answer is invalid too
* Security: `Files.dir` HTML-encodes file names in directory listings, so a file named `<img src=x onerror=...>` no longer runs script in the visitor's browser. `Redirection.redirect` and `see_other` HTML-encode the location in their HTML body. `Files.dir` also lists directories with attributes such as hidden (on Unix, names starting with `.`); they used to make the listing fail
* Security: a WebSocket connection is failed with close code 1002 (protocol error) when a client frame is unmasked, has a reserved bit set (no extension is negotiated), uses a reserved opcode, or is a control frame that is fragmented or over 125 bytes (RFC 6455 §5.1-5.5). An unmasked frame used to be read as if its first four payload bytes were the mask
* Security: HTTP/1.x request bodies have a deadline. A client has `Globals.requestBodyTimeout` (default 30 seconds) to start sending the body once the head has been read, and each byte it sends extends that by 1/`Globals.minRequestBodyDataRate` seconds (default 240 bytes per second), so a large upload over a slow link completes while a client that stalls or trickles its body is disconnected; there was no limit, so a request declaring a large `Content-Length` could hold a connection open indefinitely. Set the rate to 0 to make `requestBodyTimeout` a limit on the whole body, or the timeout to `Timeout.InfiniteTimeSpan` to disable it
* Security: `Globals.maxConnections` limits the connections each binding serves at once. At the limit the binding stops accepting, and new clients wait in the listen backlog until a connection closes, instead of each new connection allocating another connection object and its buffers without bound (`maxOps` only sizes the pool that is allocated up front). Defaults to 0, no limit; set it before starting the server
* Security: HTTP/2 frames longer than the advertised `SETTINGS_MAX_FRAME_SIZE` (16 KiB) are refused with GOAWAY(FRAME_SIZE_ERROR) from their 9-byte header; the declared length, up to 16 MiB, used to be allocated and read before it was checked
* Security: HTTP/2 request bodies are bounded by `maxContentLength`, as HTTP/1.1 ones are. A body (or declared `content-length`) over it is answered with 413 and the stream is reset with NO_ERROR, without running the web part; DATA frames were buffered without limit
* Security: HTTP/2 connections advertise and enforce `SETTINGS_MAX_CONCURRENT_STREAMS` (`Http2.maxConcurrentStreams`, default 100); there was no limit. A stream the client has reset still counts while its handler runs, so opening and resetting streams (the "rapid reset" attack, CVE-2023-44487) cannot run more handlers at once; a stream beyond the limit is refused with RST_STREAM(REFUSED_STREAM). A connection is closed with GOAWAY(ENHANCE_YOUR_CALM) when, within `Http2.abuseWindow` (10 seconds), its client resets or has refused more than `Http2.maxStreamResetsPerWindow` streams (200), or sends more than `Http2.maxNoProgressFramesPerWindow` (1000) frames that make no progress: PING, SETTINGS, PRIORITY, unknown frame types, and empty DATA or CONTINUATION frames (CVE-2019-9512, CVE-2019-9515, CVE-2019-9518, CVE-2024-27316)
* Security: an HTTP/2 handler still running when its connection ends can no longer write frames; they could reach the socket of the next client to reuse the pooled connection. Closed streams are removed from the connection's stream table once their handler has finished (each kept its request body buffer for the life of the connection), and the table is safe to use from response writers while the read loop updates it
* Security: an HTTP/2 request header value containing CR, LF or NUL resets the stream with PROTOCOL_ERROR (RFC 9113 §8.2.1), and HTTP/2 responses go through the same header check as HTTP/1.1 ones (a header name that is not a token, or CR, LF or NUL in a value, gets the error handler's response or a bare 500)
* **Behaviour change:** `request.path` decodes percent-escapes only (`Uri.UnescapeDataString`); `+` stays `+`. It used `WebUtility.UrlDecode`, which turned `+` into a space, so `/c++` became `/c  ` and files with `+` in their name were not found. A path that should contain a space arrives as `%20`
* **Behaviour change:** a request that no web part handles (the application returns `None`) is answered with `404 Not Found`, and the connection is kept alive as for any other response; the connection used to be closed without a response. HTTP/2 already answered 404
* **Behaviour change:** `maxConnectionAgeSeconds` defaults to 0, which turns the health checker's age limit off. It closed every connection 5 minutes after it was accepted, whatever it was doing, so downloads and long-running responses were cut off; idle and slow clients are now closed by `Globals.keepAliveTimeout`, `requestHeadTimeout` and `requestBodyTimeout`. Set it to restore an age limit
* **Behaviour change:** `Files.dir` leaves dot-files and dot-directories (`.env`, `.git`) out of directory listings
* A web part that sets `Connection: close` on its response now has the connection closed after it; only the request's `Connection` header was consulted, so the client was told the connection would close while the server kept it open
* `request.host` handles bracketed IPv6 literals: `[::1]` was returned as `[:`. With a port (`[::1]:8080`) it is `[::1]`, as before
* A `304 Not Modified` is sent without `Content-Length` (it carried `Content-Length: 0`, which a cache may apply to the stored response, RFC 9110 §8.6), and no body is written for 1xx, 204 and 304 responses
* Conditional requests for files follow RFC 9110 §13.1.3: `If-Modified-Since` is ignored when the request also has `If-None-Match`, and when its date is invalid (which was answered with 400). `If-Range` is supported: when it names another date or a weak entity tag, a `Range` request is answered with the whole file (200) instead of a slice of what may be a newer version
* The connection tracker behind the health checker and the request deadlines is keyed on the connection object instead of its identity hash code, which is not unique: on a collision a connection went untracked, escaping the deadlines, or untracked another one
* A request line whose version is not `HTTP/x.y` is answered with 400 when HTTP/2 is disabled; the HTTP/2 GOAWAY it gets otherwise (for h2spec) only makes sense with HTTP/2 on
* Server-side diagnostics (`[Conn:...]` and `[HealthChecker]` verbose messages, HTTP/2 stream failures) go through `Globals.writeMessage` instead of `Console`/`eprintfn`; best-effort HTTP/2 GOAWAY failures are only reported with `Globals.verbose`
* `Cookie.parseCookies` keeps cookies with one-character names (`a=1` was dropped), `Cookie.parseResultCookie` keeps `=` in values (base64 padding was cut off), and the subprotocols in `Sec-WebSocket-Protocol` are trimmed before being offered to `handShakeWithSubprotocol`'s chooser (`chat, superchat` offered `" superchat"`)
* **Behaviour change:** a header name that is not a token, which includes whitespace before the colon (`Content-Length : 5`) and folded continuation lines starting with a space or tab, is answered with 400 instead of being stored under a name with spaces in it (RFC 9112 §5.1, §5.2)
* `Expect: 100-continue` is matched case-insensitively, and the `100 Continue` is only sent for a request with a body that is within `maxContentLength`; an oversized `Content-Length` gets 413 before the client is asked to send it
* `Filters.logFormat` and `logFormatStructured` write the hour on the 24-hour clock (`HH`) as the Apache/NCSA common log format requires; they used `hh` with no AM/PM, so a request at 20:25 UTC was logged as `08:25`
* **Behaviour change:** the `logFormat`/`logFormatStructured` timestamp ends in `+0000` instead of `Z` (the time is always UTC), so common-log-format parsers such as GoAccess and AWStats read it without a custom format
* **Behaviour change:** `logFormat` and `logFormatStructured` log the connection's remote address (`ctx.clientIp false []`) instead of `ctx.clientIpTrustProxy`, which took it from `X-Forwarded-For`/`X-Real-IP` and let any client write any address into the access log. Behind a reverse proxy the log now shows the proxy's address; log `ctx.clientIpTrustProxy` yourself if the proxy is trusted to set those headers
* `WebSocket.handShake`, `handShakeTask` and `handShakeWithSubprotocol` return a context whose response is the `101 Switching Protocols` (with its `Upgrade`, `Connection`, `Sec-WebSocket-Accept` and `Sec-WebSocket-Protocol` headers) that was sent, so a logging WebPart wrapped around them logs 101 instead of the default 404. Nothing more is written to the connection after the upgrade
* Fix HTTP/1.1 connections being closed after a request whose `Connection` header named any option other than `keep-alive` (e.g. `Connection: x-private` or `Connection: keep-alive, TE`). The whole header value was compared to `keep-alive`, so the server closed the connection without sending `Connection: close`; pooling clients such as .NET `HttpClient` reused it and the next request failed with "The response ended prematurely" (GETs are retried, POST/PUT/PATCH were not). `Connection` is now read as a comma-separated, case-insensitive list (RFC 9112 §9.3): an HTTP/1.1 connection persists unless it lists `close`, an HTTP/1.0 one only if it lists `keep-alive`. A response to an HTTP/1.1 request that asked to close now carries `Connection: close`, unless the web part set `Connection` itself. `HttpContext.addKeepAliveHeader` reads the header the same way
## New in v3.7.2 (Released 2026-10-15)
* **Behaviour change:** a binding that cannot be bound (e.g. its port is already in use) is now reported to the caller. `startWebServer` throws the `SocketException` instead of returning normally, so a `startWebServer cfg app; 0` program exits with a non-zero code and supervisors (systemd `Restart=on-failure`, Docker restart policies) see the failure. With `startWebServerAsync`, `listening` raises the exception instead of never completing (a program blocked on it hung for ever, even on SIGTERM) and the server task is faulted with it. With several bindings, one that fails stops the ones that did start, so `startWebServer` throws instead of carrying on with only some of them. Stopping the server by cancelling its token still completes cleanly. Adds `AsyncResultCell.fail`
## New in v3.7.1 (Released 2026-10-15)
* Security: a client that opened a connection to an HTTPS binding and never completed the TLS handshake stopped that binding from accepting anyone else (with the default `acceptorCount = 1`, one idle TCP connection made the HTTPS site unreachable until it closed). The handshake now runs on the connection's own task instead of the accept loop, and is bounded by the new process-wide `Tcp.tlsHandshakeTimeout` (default 10 seconds; set it before starting the server). A connection whose handshake fails or times out now has its socket closed; previously the socket was left open
* `Proxy.proxy` forwards requests faithfully: the target is built from `rawPath` and `rawQuery` (it used the decoded `path` and dropped the query, so `/a/b%2Fc?x=1` arrived as `/a/b/c`), and a path on the upstream URI is kept as a prefix (`proxy (Uri "http://backend/api")` maps `/users` to `/api/users`). A request path with a `.` or `..` segment (also percent-encoded) is answered with 400 instead of being able to leave that prefix
* `Proxy.proxy` forwards every request header except hop-by-hop ones (RFC 9110 §7.6.1: `Connection`, `Keep-Alive`, `Proxy-Connection`, `TE`, `Trailer`, `Transfer-Encoding`, `Upgrade`, `Proxy-Authorization`, `Proxy-Authenticate` and any named in `Connection`), `Host`, `Content-Length` and `Expect`; it used to forward only `User-Agent`, `Accept`, `Date`, `Content-Type` and `Content-Length`, so `Authorization`, `Cookie`, API keys and the like were lost. The request body is forwarded whenever there is one (it was only forwarded for POST and PUT, so PATCH and DELETE lost theirs). `multipart/form-data` bodies are parsed by Suave before any WebPart runs and still cannot be forwarded
* `Proxy.proxy` passes any upstream status through with its reason phrase; statuses Suave has no `HttpCode` for (e.g. 207, 418) used to become 502 while the upstream body was still sent. Response headers are forwarded without hop-by-hop headers and without `Date`/`Server` (Suave writes its own), and repeated headers such as `Set-Cookie` are kept as separate headers instead of being joined with commas
* **Behaviour change:** `Proxy.proxy` no longer trusts `X-Forwarded-For`, `X-Forwarded-Proto`, `X-Forwarded-Host`, `Forwarded` or `X-Real-IP` sent by the client: `X-Forwarded-For` is the connection's address, `-Proto` and `-Host` are the scheme and `Host` the proxy received, and `Forwarded`/`X-Real-IP` are dropped. A client could send `X-Forwarded-Proto: https` over plain HTTP, or any address in `X-Forwarded-For`, and have it passed on. Behind another reverse proxy, list its address in `ProxyOptions.trustedProxies` to keep its headers and extend its `X-Forwarded-For` chain
* Security: the `HttpClient` shared by all proxies no longer keeps a cookie container. Upstream `Set-Cookie` responses were stored in it and sent with later proxied requests from every client
* Add `Proxy.proxyWith options upstream` and `Proxy.defaultProxyOptions` (`timeout`, `trustedProxies`, `dropRequestHeaders`, `onError`). The proxy answers 504 when the upstream has not sent its response headers within the timeout (30 seconds by default; there was none) and 502 when it cannot be reached; `onError` is called with the exception first. `proxy` and `proxyWith` throw `ArgumentException` straight away for an upstream that is not an absolute http/https URI
## New in v3.7.0 (Released 2026-10-15)
* Fix HTTP/2 responses whose content is a `SocketTask` being sent with status 200 and an empty body: `Files.file`, `Files.browse`, `Stream.okStream`, `Stream.okStreamChunked`, `TransferEncoding.chunked`, `EventSource.handShake` and custom writers now work over HTTP/2 (TLS with ALPN `h2`, h2c upgrade and h2c prior knowledge). Since HTTPS bindings advertise `h2` first, browsers received empty static files and event streams from 3.6.1 and earlier. The HTTP/2 writer gives the task a per-stream connection: header lines the task writes join the HEADERS frame, HTTP/1.1 chunk framing is removed, and the body goes out as flow-controlled DATA frames as it is written; once the client resets the stream, writes return an error
* HTTP/2 responses no longer carry connection-specific headers (`Connection`, `Keep-Alive`, `Proxy-Connection`, `Transfer-Encoding`, `Upgrade`, RFC 9113 §8.2.2); `Transfer-Encoding: chunked` made clients fail the stream with PROTOCOL_ERROR (curl exit 92)
* New `SuaveConfig.http2Enabled` (default `true`, also `withHttp2Enabled` and `HttpRuntime.http2Enabled`): when `false`, HTTPS bindings offer only `http/1.1` via ALPN, `Upgrade: h2c` is ignored and the HTTP/2 prior-knowledge preface is refused with 400. Code that builds `SuaveConfig` or `HttpRuntime` with a full record expression must add the field; `{ defaultConfig with ... }` is unaffected
* The h2c `101 Switching Protocols` response, and any other 1xx response, no longer carries the default `Content-Type: text/html`
* HTTP/2 response header blocks are HPACK-encoded under the connection's write lock, so concurrent streams cannot write their HEADERS frames in a different order from the encoder's dynamic table updates
* **Behaviour change:** `defaultErrorHandler` no longer returns the exception message and stack trace to "local" clients; every client gets a plain `500 Internal Server Error`. The local check used the connection address, or an `X-Forwarded-For`/`X-Real-IP` header the client could set to `127.0.0.1`; behind a reverse proxy on the same host (nginx -> 127.0.0.1) every remote client received stack traces. For development, opt in with the new `developmentErrorHandler` (`{ defaultConfig with errorHandler = developmentErrorHandler }`), which shows the HTML-encoded details to every client
* HTTP/2 requests now carry the binding they arrived on in `request.binding`; it was the default `http://0.0.0.0:8080`, so `request.binding.scheme.secure` was `false` and `request.url` was wrong for HTTPS clients that negotiated HTTP/2 (a redirect-to-HTTPS check looped for them)
* Docs: the deployment guide uses .NET 10 and the `runtime` image with a non-root user and a curl-free health check, shows graceful shutdown on SIGTERM, fixes the nginx WebSocket/keep-alive setup, uses `X509CertificateLoader`, and replaces the ASP.NET Core Module IIS example with HttpPlatformHandler; the HTTPS recipe's redirect keeps the query string and port
* `Validation.String` validators (`minLength`, `maxLength`, `exactLength`, `lengthBetween`, `matches`, `email`, `alphanumeric`, `alpha`, `numeric`, `contains`, `startsWith`, `endsWith`) return `Invalid` with "Value is required" for a `null` input instead of throwing `NullReferenceException`, e.g. for a field System.Text.Json left `null`; `notEmpty` is unchanged
* `ValidationWebParts.validationErrorsToJson` writes its output with `Utf8JsonWriter`, so fields and messages containing `"`, `\` or control characters produce valid JSON; the shape is unchanged, the output is now compact (no spaces), and characters such as `'`, `<` and non-ASCII are written as `\uXXXX` escapes
* Breaking: the `<++>` operator now preserves left-to-right order: `a <++> b` reports `a`'s errors before `b`'s and returns `a`'s value when both pass (previously the reverse). `a |> andAlso b` is unchanged
* `HttpRequest.query` returns `(key, None)` for a query key without a value (`?flag`), as documented, instead of `(key, Some "")`; `?key=` is still `(key, Some "")`. `queryFlag "flag"` is now `true` for `?flag`, and `queryParam "flag"` returns `Choice2Of2` for it. Form parsing (`form`, `formData`) is unchanged
* `pathScan`, `pathScanCi` and `Sscanf.sscanf` no longer wrap integers that are out of range for the target type: `/items/99999999999` against `pathScan "/items/%d"` with an `int` handler now declines instead of passing `1215752191`; the same applies to `int16`, `uint16` and `uint32` (and `%x`/`%X`/`%o` values that do not fit)
* **Behaviour change:** `CORS.defaultCORSConfig` no longer allows credentials (`allowCookies = false`). It used to reflect any `Origin` together with `Access-Control-Allow-Credentials: true`, which lets any web site make authenticated requests as your users. To allow credentials, list the trusted origins too: `{ defaultCORSConfig with allowedUris = InclusiveOption.Some [ "https://app.example.com" ]; allowCookies = true }`
* `cors` adds `Vary: Origin` (merged into an existing `Vary`) so caches do not serve one origin's CORS response to another
* `cors` no longer sends `Access-Control-Allow-Methods: GET,` for a single allowed method; methods are joined as `GET, POST`
* Add `CORS.withCORS config handler`, which answers preflight requests with 204 itself and runs `handler` only for actual requests, and `CORS.corsPreflight config`, which answers preflights and declines other requests (`choose [ corsPreflight cfg; cors cfg >=> app ]`). `cors cfg >=> handler` still lets the handler replace the preflight's 204, as documented
* **Behaviour change:** `RateLimit.defaultKeyExtractor` keys by the connection's remote address and ignores `X-Forwarded-For`/`X-Real-IP`, which a client could change on every request to avoid the limit. Behind a reverse proxy use the new `RateLimit.trustedProxyKeyExtractor [ proxyAddress ]`, which reads `X-Forwarded-For` only on connections from the listed proxies. `userKeyExtractor` and `headerKeyExtractor` fall back to the new default
* Each `rateLimit` WebPart keeps its own counters. All limiters used to share one store keyed only by the extracted key, so two limiters keyed by IP counted together, and limiters with different strategies denied every request after the first (e.g. a `FixedWindow` limiter returned 429 after a `SlidingWindow` one had seen the same IP). Idle entries are still cleaned up. `getStats` returns the first limiter that has an entry for the key
* Add `RateLimit.defaultRateLimitConfig`; `RateLimit.defaultConfig` is obsolete because after `open Suave.RateLimit` it shadows the server's `defaultConfig`. The obsolete alias still shadows it until it is removed; use `Web.defaultConfig` meanwhile
* `securityHeaders` replaces headers of the same name already on the response instead of adding a second copy (e.g. two `Cache-Control` headers)
* Security header presets send `X-XSS-Protection: 0` instead of `1; mode=block`. `strictConfig` no longer sends the deprecated `block-all-mixed-content` or HSTS `preload` (opt in with `withHSTS 31536000 true true`), and sends `Cache-Control: no-store` instead of `no-store, no-cache`
* `Files.sendFile` (and so `file`, `browse`, `browseHome`, `browseFile`) treats `Range` byte positions as inclusive: `bytes=2-5` is now answered with `Content-Range: bytes 2-5/10` and four bytes instead of three. Open-ended (`bytes=5-`) and suffix (`bytes=-3`) ranges are supported, a range past the end is clamped, a range starting at or after the end is answered with `416` and `Content-Range: bytes */<length>`, and malformed, multi-range or non-`bytes` headers get the whole file. Partial responses are never compressed
* `Files.sendFile` no longer sends `Content-Range` on full `200` responses, compressed or not; it is only sent with `206` and `416`
* Upload temp files written for `request.files` are deleted once the response has been written (or the connection ends) instead of being left in the temp folder. Move or copy an upload during the request to keep it; streaming it back with `Files.sendFile` still works. Files written by a custom `filePartSink` are not touched
* `Files.browse`, `browseHome`, `browseFile`, `browseFileHome` and `dir` decline a request whose path escapes the root (such as `/../secret.txt`) instead of throwing, so it gets the application's 404 rather than a 500. New `Files.tryResolvePath`; `resolvePath` still throws
* When the compressed-files folder cannot be written to (the default, `AppContext.BaseDirectory`, is read-only under `dotnet fsi` and in read-only containers), compressible files are served uncompressed instead of the connection being closed without a response; the failure is reported once per folder through `Globals.writeMessage`
* Docs: the file upload recipe and the file handling guide no longer build the destination path from the client-supplied file name, which allowed writing outside the upload folder with `filename=../../x`
* The Suave.DotLiquid package declares `DotLiquid >= 2.3.197`; 3.6.1 and earlier declared `DotLiquid` with no lower bound (`0.0`), so NuGet picked DotLiquid 0.0.0 and the first render failed with `MissingMethodException` (`Template.set_NamingConvention`). Workaround for those versions: reference `DotLiquid` 2.3.197 explicitly. The DotLiquid docs now use `| escape` in their examples (DotLiquid does not HTML-escape output) and cover the response charset and template field naming
* `open Suave` no longer shadows F#'s `Result.Ok`/`Result.Error`: the parser's `ScanResult` type (`NeedMore | Found | Error`) leaked its `Error` case into the `Suave` namespace, so bare `Error "x"` or `| Error e ->` in user code resolved to it. `ScanResult` is now internal and requires qualified access, and `HttpReader.scanMarker` and `HttpReader.skip`, which returned it, are now internal too. Code that matched on `ScanResult` or called those members must use `HttpReader.readUntilPattern` instead
* Fix multipart/form-data bodies whose `multipart/mixed` part is followed by another part: the parser did not wait for the rest of the outer boundary line to be skipped, so when that data had not arrived yet the request hung or lost the parts after it
* Security: `EventSource.data` and `EventSource.send` write one `data:` line per line of the data (split on CRLF, LF and CR), so line breaks in a message can no longer end the event and inject fields or extra events (e.g. `Message.create "1" "hello\n\nevent: admin\ndata: x"` produced a second `admin` event). `esId`, `eventType`, `comment` and the message `id`/`type` have CR and LF removed. `send` now writes the whole message in one write
* Write failures are no longer swallowed, so streaming loops stop when the client disconnects (an `EventSource.send` loop used to keep running forever): `Connection.asyncWriteBytes`, `Connection.writeChunk`, `EventSource.send`/`data`/`comment`/`dispatch`/…, `transferStream` and `transferStreamChunked` raise the new `Suave.Sockets.SocketWriteException` (an `IOException` carrying the socket `Error`) when a write fails, which ends the response and closes the connection. New non-throwing variants return `Task<Result<unit, Error>>`: `Connection.tryWriteBytes`, `Connection.tryFlush`, `Connection.tryWriteChunk`, `Connection.tryWriteLastChunk`, `EventSource.trySend` and `EventSource.tryComment`. `TcpTransport`/`SslTransport.write` return `Error` instead of throwing when the socket is already shut down
* `Connection.writeChunk` writes the raw bytes: it converted them to a UTF-8 string first, so non-UTF-8 data was corrupted and no longer matched the declared chunk length (`FF FE 00` was declared as 3 bytes and sent as 7). New `Connection.writeLastChunk` / `tryWriteLastChunk` write the terminating `0\r\n\r\n` chunk (as `writeChunk [||]` does)
* `TransferEncoding.chunked` answers 200 when the response still has the initial 404 status of a fresh response (`TransferEncoding.chunked writer` alone used to answer 404); any other status set before it is kept, and a chunked 404 can be sent with `TransferEncoding.chunked writer >=> Writers.setStatus HTTP_404`. The response headers are now flushed before the writer runs, so writers can write straight to `conn.transport`
* Breaking: `EventSource.handShake` keeps the headers already set on the response (it replaced them all) and no longer sends `Access-Control-Allow-Origin: *`. To allow cross-origin `EventSource` clients, compose it with `Writers.setHeader "Access-Control-Allow-Origin" "*"` (or your origin) or `CORS.cors`. `Content-Type` is always `text/event-stream; charset=utf-8`; `Cache-Control: no-cache` and `X-Accel-Buffering: no` are added unless already set
* WebSocket frames are limited to `SuaveConfig.webSocketMaxFrameSize` bytes (new field, default 16 MiB; also on `HttpRuntime`). A frame announcing a larger payload is answered with a Close frame carrying code 1009 and the connection is dropped before any buffer is allocated or the `readIntoByteSegment` length function is called; previously a client could announce up to 2 GB per frame and `read ()` allocated it up front. Override per socket with `WebSocket.maxFrameSize`. Code that builds `SuaveConfig` or `HttpRuntime` without `{ defaultConfig with ... }` / `{ HttpRuntime.empty with ... }` must set the new field
* An exception thrown by a WebSocket handler (`handShake`, `handShakeTask`, `handShakeWithSubprotocol`) is reported through `Globals.writeMessage` and answered with a Close frame carrying code 1011 (new `CloseCode.CLOSE_INTERNAL_ERROR`); previously it escaped and Suave wrote an `HTTP/1.1 500` response, with the exception text for local clients, onto the upgraded connection
* `handShake` no longer writes an `HTTP/1.1 404 Not Found` response onto the connection when the WebSocket handler finishes, and a refused handshake now gets its `400 Bad Request` / `405 Method Not Allowed` instead of `404`
* Close frames sent by Suave carry a two-byte status code as RFC 6455 requires (they sent four bytes, so clients read status 0)
* `101 Switching Protocols` (and other 1xx) responses no longer get a default `Content-Type: text/html` header
* WebSocket docs and recipes check the `Origin` header before `handShake` (cross-site WebSocket hijacking), answer Ping with Pong and Close with Close, and the broadcast recipe uses a `MailboxProcessor` hub that drops clients whose send fails

## New in v3.6.1 (Released 2026-10-07)
* Keep-alive CPU per request is now within ≈1% of ASP.NET Core Minimal API on Linux with the server pinned to 4 cores (8.98 vs 8.89 µs, down from ≈9.7 µs in v3.6.0) (#865)
* Suave is compiled without F# `.tail` calls: `async` continuations in `bind` (`>=>`), `choose`, `tryThen`, `inject`, `<|>`, the router and others passed the `HttpContext` struct on as a tail call, which went through the runtime's slow, copying tail-call helper (#865)
* The request head is taken from the input with one pipe read and parsed in place, instead of three read/advance pairs; `TcpTransport` no longer takes a lock to fetch the socket on every read and write (#865)
* Benchmarks: `benchmarks/cpu-per-request.sh` measures server CPU time per request; `benchmarks/HTTP_COMPARISON.md` documents the pinned-core and `perf` profiling method (#865)

## New in v3.6.0 (Released 2026-10-05)
* Keep-alive performance: allocations per request fall from ≈5.7 KB to ≈1.24 KB for a routed empty response. In a same-host Linux comparison against ASP.NET Core Minimal API, Suave is now ahead at 256 connections and within ≈5% at 64 (#862, #864):
  * the connection's request loop waits for a complete request head, then parses the request line and headers synchronously; fragmented, oversized (beyond the 8 KiB line buffer), non-HTTP/1.x and body-carrying requests continue on the streaming parser
  * a request whose parsing, web part and response complete synchronously allocates no `Task`; `processRequest` and `run` keep their `Task` signatures
  * TCP and HTTPS reads and web part executions complete through reusable per-connection completion sources instead of a `task { }` wrapper and `Async.StartImmediateAsTask` per request; web part errors are recovered there with the same semantics as `async.TryWith`
  * reads no longer register on the server's cancellation token individually: each connection registers once and is shut down when the server stops, which also ends a pending read
  * no error message allocations for absent request headers, h2c checks only for `Upgrade: h2c` requests, allocation-free `Content-Length` formatting, status line and ASCII response headers written without task state or `ToLowerInvariant`, no URL decoding of paths without escapes, and a single exact-route lookup in `Router`
* New `HttpReader` members (`requestHeadReady`, `receive`, `commitReceived`, `tryReadRequestLineBuffered`, `tryReadHeadersBuffered`) used by the request loop (#862)
* Request header names are matched with ordinal case-insensitive comparison; names with invalid Unicode no longer match through linguistic equivalence (#862)
* Add `Globals.messageWriter` to redirect or silence Suave's own console messages (startup banner, "Stopping TCP server", websocket disconnects); the test suite uses it to avoid a Console lock deadlock with Expecto that caused intermittent hangs (#863)
* Evict obsolete compressed artifacts: a recompressed resource's superseded copy is now deleted as part of the atomic cache swap, and the `_temporary_compressed_files` folder is swept - age- and count-bounded, see `Compression.cleanupFolder` - on server startup and shutdown (#655)
* Cached compressed copies that have gone missing from disk are treated as a cache miss instead of failing the request
* Benchmarks: a Minimal API comparison server, balanced comparison and profiling scripts, and an exact per-request allocation probe; see `benchmarks/HTTP_COMPARISON.md` (#862)

## New in v3.5.0 (Released 2026-09-09)
* Connection health checker: `startHealthChecker` now takes the server's cancellation token and returns a disposable handle, which each connection pool owns and disposes; `stopHealthChecker` actually cancels the loop (#854)
* Mark EventSource (SSE) connections as long-lived so the health checker's maximum connection age no longer closes them, and reset the flag when the stream ends (#854)
* Add hideStartupMessage config flag to silence the listener banner (#850)
* Preserve Secure on CookieStateStore updates (#852)
* Include compression algorithm in the file-cache key (#848)
* Fix canonicalization issue in Files.resolvePath (#847)

## New in v3.4.6 (Released 2026-08-26)
* Fix static file fallback for missing resources (#844)

## New in v3.4.5 (Released 2026-08-26)
* Packages now declare the Apache-2.0 license as an SPDX expression (`licenseExpression`, with `licenseUrl` kept at the canonical `licenses.nuget.org` address for older clients) and carry repository metadata
* Allow consuming projects to use FSharp.Core versions newer than 10.0.102 (#840)
* Refresh `README.md` to describe current v3.x capabilities and remove the legacy Jekyll `docs/` tree in favor of `website/` (guides) and `docs-api/` (API reference)
* Modernize the reverse proxy to use `System.Net.Http.HttpClient` (shared, static instance) instead of the obsolete `WebRequest`/`HttpWebRequest` API
* Proxy: set `X-Forwarded-For` from the client address (appending to any existing chain), target `Host` at the upstream authority, and forward the client's host/scheme as `X-Forwarded-Host`/`X-Forwarded-Proto`
* Fix HPACK empty string and overlong len decode

## New in v3.4.4 (Released 2026-07-13)
* HPACK bomb defence: bound decoded header-list size and reassembly buffer (#829)

## New in v3.4.3 (Released 2026-06-01)
* Fix broken While implementation in the socket CE (00ab06e)

## New in v3.4.2 (Released 2026-05-31)
* Fix CPU spin in readPostData on zero-length first pipe segment (8c2c1d6)

## New in v3.4.1 (Released 2026-05-30)
* Fix CPU spin on half-closed WebSocket (#828)

## New in v3.4.0 (Released 2026-05-18)
* Full HTTP/2 support.

## New in v3.4.0-beta (Released 2026-05-14)
* Full HTTP/2 support.

## New in v3.3.1 (Released 2026-05-06)
* Multiple listening sockets / SO_REUSEPORT support on Linux/BSD.
* Several performance optimizations.

## New in v3.3.1-beta3 (Released 2026-05-06)
* Multiple listening sockets / SO_REUSEPORT support on Linux/BSD.

## New in v3.3.1-beta2 (Released 2026-05-05)
* Remove unneeded pipe lock, optimize write response.

## New in v3.3.1-beta1 (Released 2026-05-05)
* Reduce string allocations, vectorized line-marker scanning.

## New in v3.3.1-beta (Released 2026-05-04)
* Several performance optimizations (#798)

## New in v3.3.0 (Released 2026-05-02)
* Add optional FilePartSink to configuration record to stream uploads without temp files. (#796)

## New in v3.2.3 (Released 2026-01-16)
* Update dependencies.

## New in v3.2.2 (Released 2026-01-13)
* FIX: Remove incorrect raise exception within accept loop leading to premature exit.

## New in v3.2.1 (Released 2026-01-04)
* Rewrite connection shutdown sequence to avoid race conditions under high concurrency load.

## New in v3.2.0 (Released 2025-12-11)
* Target .NET 10

## New in v3.2.0-beta (Released 2025-12-11)
* Target .NET 10

## New in v3.1.1 (Released 2025-12-11)
* FIX: Equal signs in query parameter values are not parsed correctly (#774)

## New in v3.1.0 (Released 2025-12-9)
* Target .NET 9
* Rewrite of internals using Task, Memory and Pipelines.
* Many optimizations focusing on reducing memory allocations, improving throughput, and lowering latency.
* Rate limiting, security headers, validation webparts and new router module.

## New in v3.1.0-beta8 (Released 2025-12-6)
* Correct the connection shutdown sequence.

## New in v3.1.0-beta7 (Released 2025-11-24)
* FIX: Flush after serving a file.

## New in v3.1.0-beta6 (Released 2025-11-24)
* Improved KMP string matching algorithm
* Get rid of Globals.numberOfClients

## New in v3.1.0-beta5 (Released 2025-11-23)
* FIX: HTTP response data bleeding between requests during stress load

## New in v3.1.0-beta4 (Released 2025-11-23)
* Security fix: clear buffers for reuse.
* Handle malformed HTTP headers.

## New in v3.1.0-beta3 (Released 2025-11-22)
* Implements a connection health monitor.

## New in v3.1.0-beta2 (Released 2025-11-19)
* Enable SSL/TLS support.
* Adopting ValueTask<T> to achieve allocation-free synchronous completions
* Plus many more performance optimizations.

## New in v3.1.0-beta1 (Released 2025-11-05)
* Rate limiting, security headers, validation webparts and new router module.

## New in v3.1.0-beta (Released 2025-11-02)
* Target net9.0
* Many optimizations focusing on reducing memory allocations, improving throughput, and lowering latency.

## New in v2.7.0-beta1 (Released 2023-07-03)
* Rewrite of internals using Task, Memory and Pipelines. Introduces breaking changes.

## New in v2.7.0-beta (Released 2023-03-03)
* Target net7.0
* Introduces `okStream` and `okStreamChunked` (#765)

## New in v2.6.2 (Released 2022-01-26)
* Removing keys from session state (#757)
* FIX: Issue parsing boundary from multipart/form-data Content-Type header (#759)

## New in v2.6.1 (Released 2021-05-15)
* Allow to set custom Server header (#755)
* Report assigned ephemeral port  when binding to port 0 (#754)

## New in v2.6.0 (Released 2020-12-07)
* Target netstandard2.1 and drop net461
* Introduces proxy web part
* Optimization: use byte arrays instead of strings for hardcoded literals
* FIX: Sequence map bug in getHeaders (#747)

## New in v2.6.0-beta (Released 2020-07-18)
* Makes HttpContext.userState a mutable dictionary enabling global user state per request.
* FIX: Prevent showing detailed errors when proxied
* Removes Owin module.
* Removes lensed properties.

## New in v2.5.6 (Released 2019-09-06)
* Added method NOT_IMPLEMENTED (#733)
* FIX: CoreRT compiled binaries not working (#735)

## New in v2.5.5 (Released 2019-06-04)
* Support for "x-forwarded-for".
* A few changes to logging.

## New in v2.5.4 (Released 2019-04-14)
* Fix compilation error (#728)

## New in v2.5.3 (Released 2018-11-10)
* Fix regression in Owin module (#717)

## New in v2.5.2 (Released 2018-10-11)
* Fixes type name collision issue (#715)

## New in v2.5.1 (Released 2018-09-29)
* Fix multiple problems with last-modified handling (#713).
* Introduces combinator `Redirection.see_other` (#712).

## New in v2.5.0 (Released 2018-09-08)
* This release brings a few performance fixes which allows Suave to start competing in the TechEmpower Framework Benchmarks.
* Fix #706 - Websockets don't work in Firefox.
* This release also includes breaking changes in the Suave.Logging namespace as we diverge from Logary facade.

## New in v2.5.0-beta2 (Pre-released 2018-07-31)
* Fix #706 - Websockets don't work in firefox

## New in v2.5.0-beta (Pre-released 2018-07-27)
* Performance optimizations (mostly by removing harmful or unneeded async code)

## New in v2.4.3 (Released 2018-06-24)
* Fix #702 - Can't parse  negatives number in forms

## New in v2.4.2 (Released 2018-06-20)
* Improve pathScan logic

## New in v2.4.1 (Released 2018-06-10)
* Removed external source code references from build process to address licensing concerns.

## New in v2.4.0 (Released 2018-04-23)
* Cleanup of non-.Net Core cruft (reducing maintenance burden)
* Move build to FAKE 5
* Upgrade Logary Facade to v3 (Gauge Int64 -> Float)
* More liberal nuget constrains
