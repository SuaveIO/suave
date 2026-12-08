namespace Suave

open Suave.Operators
open Suave.Sockets
open System.Threading.Tasks

module Response =

  let response (statusCode : HttpCode) (content : byte []) =
    fun (ctx : HttpContext) ->
      let response =
        { ctx.response with status = statusCode.status; content = Bytes content }
      { ctx with response = response } |> succeed

module Writers =

  open System

  let setStatus (status : HttpCode) : WebPart =
    fun ctx ->
      { ctx with response = { ctx.response with status = status.status }}
      |> succeed

  let setStatusCode (code : int) : WebPart =
    fun ctx ->
      { ctx with response = { ctx.response with status = { ctx.response.status with code = code }}}
      |> succeed

  let setStatusReason (reason : string) : WebPart =
    fun ctx ->
      { ctx with response = { ctx.response with status = { ctx.response.status with reason = reason }}}
      |> succeed

  let setHeader key value (ctx : HttpContext) =
    let headers' =
      (key, value)
      :: (ctx.response.headers |> List.filter (fst >> String.equalsCaseInsensitive key >> not))

    { ctx with response = { ctx.response with headers = headers' } }
    |> succeed

  let setHeaderValue key value (ctx : HttpContext) =
    let headers' =
      let rec iter = function
        | [] ->
          [key, value]

        | (existingKey, existingValue) :: hs
          when String.equalsCaseInsensitive key existingKey ->
          // Deliberately side-stepping lowercase-uppercase and just doing a F# (=)
          // compare.
          // This can be changed via PR/discussion.
          if Array.exists ((=) value) (String.splita ',' existingValue) then
            ctx.response.headers
          else
            (key, String.Concat [| existingValue; ","; value |]) :: hs

        | h :: hs ->
          h :: iter hs

      iter ctx.response.headers

    { ctx with response = { ctx.response with headers = headers' } }
    |> succeed

  let addHeader key value (ctx : HttpContext) =
    let headers' =
       List.append ctx.response.headers [key, value]

    { ctx with response = { ctx.response with headers = headers' } }
    |> succeed

  let setUserData key value (ctx : HttpContext) =
    if ctx.userState.ContainsKey key then
      ctx.userState.[key] <- box value
    else
      ctx.userState.Add(key, box value)
    succeed ctx

  let unsetUserData key (ctx : HttpContext) =
    ctx.userState.Remove(key) |> ignore
    succeed ctx

  // TODO: I'm not sure about having MIME types in the Writers module
  let createMimeType name compression =
    { name=name; compression=compression } |> Some

  let defaultMimeTypesMap (ext:string) =
    match ext with
    | ".bmp" -> createMimeType "image/bmp" false
    | ".css" -> createMimeType "text/css" true
    | ".gif" -> createMimeType "image/gif" false
    | ".png" -> createMimeType "image/png" false
    | ".svg" -> createMimeType "image/svg+xml" true
    | ".ico" -> createMimeType "image/x-icon" false
    | ".xml" -> createMimeType "application/xml" true
    | ".js"  -> createMimeType "application/javascript" true
    | ".json" -> createMimeType "application/json" true
    | ".map"  -> createMimeType "application/json" true
    | ".htm"
    | ".html" -> createMimeType "text/html" true
    | ".jpe"
    | ".jpeg"
    | ".jpg" -> createMimeType "image/jpeg" false
    | ".exe" -> createMimeType "application/exe" false
    | ".pdf" -> createMimeType "application/pdf" false
    | ".txt" -> createMimeType "text/plain" true
    | ".ttf" -> createMimeType "application/x-font-ttf" true
    | ".otf" -> createMimeType "application/font-sfnt" true
    | ".woff" -> createMimeType "application/font-woff" false
    | ".woff2" -> createMimeType "application/font-woff2" false
    | ".eot" -> createMimeType "application/vnd.ms-fontobject" false
    | _      -> None

  let setMimeType mimeType = setHeader "Content-Type" mimeType

  let compress : WebPart =
    fun ctx ->
      if not (isNull ctx.userState) then
        ctx.userState.[Compression.OptInKey] <- box true
      succeed ctx

// 1xx
module Intermediate =

  open System
  open Response

  let CONTINUE : WebPart =
    response HTTP_100 [||]

  let SWITCHING_PROTO : WebPart =
    response HTTP_101 [||]

// 2xx
module Successful =
  open System.Text
  open Response

  let ok bytes : WebPart =
    fun ctx -> { ctx with response = { ctx.response with status = HTTP_200.status; content = Bytes bytes }} |> succeed

  let OK (body:string) = ok (Encoding.UTF8.GetBytes body)

  let created bytes = response HTTP_201 bytes

  let CREATED (body:string) = created (Encoding.UTF8.GetBytes body)

  let accepted bytes = response HTTP_202 bytes

  let ACCEPTED (body:string) = accepted (Encoding.UTF8.GetBytes body)

  let no_content : WebPart =
    fun ctx -> { ctx with response = { status = HTTP_204.status; headers = ctx.response.headers; content = Bytes [||]; writePreamble = true }} |> succeed

  let NO_CONTENT = no_content

// 3xx
module Redirection =
  open System.Text
  open Response
  open Writers

  let moved_permanently location =
    setHeader "Location" location
    >=> response HTTP_301 [||]

  let MOVED_PERMANENTLY location = moved_permanently location

  let found location =
    setHeader "Location" location
    >=> response HTTP_302 [||]

  let FOUND location = found location

  let redirect location =
    setHeader "Location" location
    >=> setHeader "Content-Type" "text/html; charset=utf-8"
    >=> response HTTP_302 (
      Encoding.UTF8.GetBytes("<html>
  <body>
    <a href=\"" + System.Net.WebUtility.HtmlEncode location + "\">" + HTTP_302.message + "</a>
  </body>
</html>"))

  let see_other location =
    setHeader "Location" location
    >=> setHeader "Content-Type" "text/html; charset=utf-8"
    >=> response HTTP_303 (
      Encoding.UTF8.GetBytes("<html>
  <body>
    <a href=\"" + System.Net.WebUtility.HtmlEncode location + "\">" + HTTP_303.message + "</a>
  </body>
</html>"))

  let not_modified : WebPart =
    fun ctx -> { ctx with response = {status = HTTP_304.status; headers = []; content = Bytes [||]; writePreamble = true }} |> succeed

  let NOT_MODIFIED : WebPart =
    not_modified

// 4xx
module RequestErrors =
  open System.Text
  open Response
  open Writers

  let bad_request bytes = response HTTP_400 bytes

  let BAD_REQUEST (body:string) = bad_request (Encoding.UTF8.GetBytes body)

  /// 401: see http://stackoverflow.com/questions/3297048/403-forbidden-vs-401-unauthorized-http-responses/12675357
  let unauthorized bytes =
    setHeader "WWW-Authenticate" "Basic realm=\"protected\""
    >=> response HTTP_401 bytes

  let UNAUTHORIZED (body:string) = unauthorized (Encoding.UTF8.GetBytes body)

  let challenge = UNAUTHORIZED HTTP_401.message

  let forbidden bytes = response HTTP_403 bytes

  let FORBIDDEN (body:string) = forbidden (Encoding.UTF8.GetBytes body)

  let not_found bytes = response HTTP_404 bytes

  let NOT_FOUND (body:string) = not_found (Encoding.UTF8.GetBytes body)

  let method_not_allowed bytes = response HTTP_405 bytes

  let METHOD_NOT_ALLOWED (body:string) = method_not_allowed (Encoding.UTF8.GetBytes body)

  let not_acceptable bytes = response HTTP_406 bytes

  let NOT_ACCEPTABLE (body:string) = not_acceptable (Encoding.UTF8.GetBytes body)

  let request_timeout = response HTTP_408 [||]

  // all-caps req.timeout elided intentionally, as nothing can be passed to
  // a writing client

  let conflict bytes = response HTTP_409 bytes

  let CONFLICT (body:string) = conflict (Encoding.UTF8.GetBytes body)

  let gone bytes = response HTTP_410 bytes

  let GONE (body:string) = gone (Encoding.UTF8.GetBytes body)

  let unsupported_media_type bytes = response HTTP_415 bytes

  let UNSUPPORTED_MEDIA_TYPE (body:string) = unsupported_media_type (Encoding.UTF8.GetBytes body)

  let unprocessable_entity bytes = response HTTP_422 bytes

  let UNPROCESSABLE_ENTITY (body:string) = unprocessable_entity (Encoding.UTF8.GetBytes body)

  let precondition_required bytes = response HTTP_428 bytes

  let PRECONDITION_REQUIRED (body:string) = precondition_required (Encoding.UTF8.GetBytes body)

  let too_many_requests bytes = response HTTP_429 bytes

  let TOO_MANY_REQUESTS (body:string) = too_many_requests (Encoding.UTF8.GetBytes body)

module ServerErrors =

  open System.Text
  open Response

  let internal_error bytes = response HTTP_500 bytes

  let INTERNAL_ERROR (body:string) = internal_error (Encoding.UTF8.GetBytes body)

  let not_implemented bytes = response HTTP_501 bytes

  let NOT_IMPLEMENTED (body:string) = not_implemented (Encoding.UTF8.GetBytes body)

  let bad_gateway bytes = response HTTP_502 bytes

  let BAD_GATEWAY (body:string) = bad_gateway (Encoding.UTF8.GetBytes body)

  let service_unavailable bytes = response HTTP_503 bytes

  let SERVICE_UNAVAILABLE (body:string) = service_unavailable (Encoding.UTF8.GetBytes body)

  let gateway_timeout bytes = response HTTP_504 bytes

  let GATEWAY_TIMEOUT (body:string) = gateway_timeout (Encoding.UTF8.GetBytes body)

  let invalid_http_version bytes = response HTTP_505 bytes

  let INVALID_HTTP_VERSION = invalid_http_version (Encoding.UTF8.GetBytes HTTP_505.message)

module Filters =
  open Suave.Utils.AsyncExtensions
  open System
  open System.Text
  open System.Text.RegularExpressions

  module private Option =
    let iff b x =
      if b then Some x else None

  let path pathAfterDomain (x : HttpContext) =
    async.Return (Option.iff (pathAfterDomain = x.request.path) x)

  let pathCi pathAfterDomain (x : HttpContext) =
    async.Return (Option.iff (String.Equals(pathAfterDomain, x.request.path, StringComparison.CurrentCultureIgnoreCase)) x)

  let pathStarts (pathAfterDomainSubstr:string) (x : HttpContext) =
    async.Return (Option.iff (x.request.path.StartsWith pathAfterDomainSubstr) x)

  let pathStartsCi pathAfterDomainSubstr (x : HttpContext) =
    async.Return (Option.iff (x.request.path.StartsWith (pathAfterDomainSubstr, StringComparison.CurrentCultureIgnoreCase)) x)

  let url x = path x

  let ``method`` (method : HttpMethod) (x : HttpContext) =
    async.Return (Option.iff (method = x.request.``method``) x)

  let isSecure (x : HttpContext) =
    async.Return (Option.iff x.runtime.matchedBinding.scheme.secure x)

  let hasFlag flag (ctx : HttpContext) =
    if ctx.request.queryFlag flag then succeed ctx else fail

  let pathRegex pathAfterDomainRegex (x : HttpContext) =
    async.Return (Option.iff (Regex.IsMatch(x.request.path, pathAfterDomainRegex)) x)

  let urlRegex x = pathRegex x

  let host hostname (x : HttpContext) =
    async.Return (Option.iff (String.equalsOrdinalCI x.request.clientHostTrustProxy hostname) x)

  let serverHost hostname (x : HttpContext) =
    async.Return (Option.iff (String.equalsOrdinalCI x.request.host hostname) x)

  let clientHost hostname x = host hostname x

  // see http://www.w3.org/Protocols/rfc2616/rfc2616-sec9.html

  let GET     (x : HttpContext) = ``method`` HttpMethod.GET x
  let POST    (x : HttpContext) = ``method`` HttpMethod.POST x
  let DELETE  (x : HttpContext) = ``method`` HttpMethod.DELETE x
  let PUT     (x : HttpContext) = ``method`` HttpMethod.PUT x
  let HEAD    (x : HttpContext) = ``method`` HttpMethod.HEAD x
  let CONNECT (x : HttpContext) = ``method`` HttpMethod.CONNECT x
  let PATCH   (x : HttpContext) = ``method`` HttpMethod.PATCH x
  let TRACE   (x : HttpContext) = ``method`` HttpMethod.TRACE x
  let OPTIONS (x : HttpContext) = ``method`` HttpMethod.OPTIONS x

  let getUserName (ctx : HttpContext) =
    match ctx.userState.TryGetValue "userName"  with true, x -> x :?> string | false, _ -> "-"

  /// Formats the request in the Apache/NCSA common log format. The address is
  /// the connection's remote address; `X-Forwarded-For`/`X-Real-IP` are not
  /// used because any client can set them.
  let logFormat (ctx : HttpContext) =

    let dash = function | "" | null -> "-" | x -> x
    let ci = Globalization.CultureInfo("en-US")
    let processId = System.Diagnostics.Process.GetCurrentProcess().Id.ToString()
    (ctx.clientIp false []).ToString() + " " +
    processId + " " + //TODO: obtain connection owner via Ident protocol
                       // Authentication.UserNameKey
    (getUserName ctx) + " [" +
    (DateTime.UtcNow.ToString("dd/MMM/yyyy:HH:mm:ss '+0000'", ci)) + "] \"" +
    (string ctx.request.``method``) + " " +
    ctx.request.url.AbsolutePath + " " +
    ctx.request.httpVersion + "\" " +
    ctx.response.status.code.ToString() + " " +
    (match ctx.response.content with
    | Bytes bs -> bs.Length.ToString()
    | _ -> "0")

  /// `logFormat` as a message template and its fields.
  let logFormatStructured (ctx : HttpContext) =
    let fieldList : (string*obj) list = [
      "clientIp", box (ctx.clientIp false [])
      "processId", box (System.Diagnostics.Process.GetCurrentProcess().Id.ToString())
      "userName", box (getUserName ctx)
      "utcNow", box DateTime.UtcNow
      "requestMethod", box (ctx.request.``method``)
      "requestUrlPath", box (ctx.request.url.AbsolutePath)
      "httpVersion", box ctx.request.httpVersion
      "httpStatusCode", box ctx.response.status.code
      "responseContentLength", box (match ctx.response.content with | Bytes bs -> bs.Length | _ -> 0)
    ]
    "{clientIp} {processId} {userName} [{utcNow:dd/MMM/yyyy:HH:mm:ss '+0000'}] \"{requestMethod} {requestUrlPath} {httpVersion}\" {httpStatusCode} {responseContentLength}", fieldList |> Map

  open Suave.Sscanf

  let pathScan (pf : PrintfFormat<_,_,_,_,'t>) (h : 't ->  WebPart) : WebPart =

    let scan url =
      try
        let r = sscanf pf url
        Some r
      with _ -> None

    let F (r:HttpContext) =
      match scan r.request.path with
      | Some p ->
        let part = h p
        part r
      | None ->
        fail
    F

  let pathScanCi (format : PrintfFormat<_,_,_,_,'t>) (handler : 't ->  WebPart) : WebPart =
    let scan path =
      try
        let extract = sscanfci format path
        Some extract
      with _ ->
        None

    let part (context:HttpContext) =
      match scan context.request.path with
      | Some extract ->
        handler extract context
      | None ->
        fail
    part

  [<System.Diagnostics.CodeAnalysis.RequiresDynamicCode(
    "urlScan delegates to pathScan / Suave.Sscanf. Use Suave.Router for AOT.")>]
  let urlScan s x = pathScan s x

  [<System.Diagnostics.CodeAnalysis.RequiresDynamicCode(
    "urlScanCi delegates to pathScanCi / Suave.Sscanf. Use Suave.Router for AOT.")>]
  let urlScanCi s x = pathScanCi s x

  let timeoutWebPart (timeout : TimeSpan) (child : WebPart) : WebPart =
    fun (ctx : HttpContext) -> async {
      try
        return! Async.WithTimeout (timeout, child ctx)
      with
        | :? TimeoutException ->
          return! Response.response HttpCode.HTTP_408 (Encoding.UTF8.GetBytes "Request Timeout") ctx
          }

/// not part of the public API at this point
module ServeResource =

  open System

  open Writers
  open Redirection
  open RequestErrors
  open Suave.Utils

  // If a response includes both an Expires header and a max-age directive,
  // the max-age directive overrides the Expires header, even if the Expires header is more restrictive
  // 'Cache-Control' and 'Expires' headers should be left up to the user
  let resource key exists getLast getExtension (getEtag : string -> string option)
                (send : string -> bool -> WebPart)
                ctx =

    let resourceExists = exists key

    let etag =
      if resourceExists then getEtag key
      else None

    let setEtagHeader : WebPart =
      match etag with
      | Some e -> setHeader "ETag" e
      | None -> succeed

    let sendIt name compression =
      setHeader "Last-Modified" ((getLast key : DateTimeOffset).ToString("R"))
      >=> setEtagHeader
      >=> setHeader "Vary" "Accept-Encoding"
      >=> setMimeType name
      >=> send key compression

    // RFC 7232 section 3.2: If-None-Match uses weak comparison. Since
    // both the request tag and our own tag are compared as opaque strings
    // after trimming, weak validators (W/"...") match correctly when the
    // client echoes back what we sent.
    let ifNoneMatchMatches () =
      match etag, ctx.request.header "if-none-match" with
      | Some e, Choice1Of2 v ->
        v.Split(',')
        |> Array.exists (fun tag ->
             let t = tag.Trim()
             t = "*" || t = e)
      | _ -> false

    if resourceExists then
      let mimes = ctx.runtime.mimeTypesMap (getExtension key)
      match mimes with
      | Some value ->
        if ifNoneMatchMatches () then
          (NOT_MODIFIED >=> setEtagHeader) ctx
        // RFC 9110 §13.1.3: If-Modified-Since is ignored when the request
        // also has If-None-Match, and when its value is not a valid date.
        elif (match ctx.request.header "if-none-match" with Choice1Of2 _ -> true | _ -> false) then
          sendIt value.name value.compression ctx
        else
          match ctx.request.header "if-modified-since" with
          | Choice1Of2 v ->
            match Parse.dateTimeOffset v with
            | Choice1Of2 date ->
              let lm = getLast key
              // RFC1123 is only precise to the second so the comparison must be done with this precision
              let lmSeconds = new DateTimeOffset(lm.Year, lm.Month, lm.Day, lm.Hour, lm.Minute, lm.Second, lm.Offset)
              if lmSeconds > date then sendIt value.name value.compression ctx
              else (NOT_MODIFIED >=> setEtagHeader) ctx
            | Choice2Of2 _parse_error -> sendIt value.name value.compression ctx
          | Choice2Of2 _ ->
            sendIt value.name value.compression ctx
      | None ->
        fail
    else
      fail

module ContentRange =
  open System
  open System.Globalization
  open System.IO
  open Suave.Utils

  /// What a `Range` request header asks of a resource of a known length.
  type internal RangeRequest =
    /// No usable range: the header is absent, malformed, uses a unit other than
    /// `bytes` or asks for several ranges. The whole resource is sent (200).
    | NoRange
    /// The inclusive byte range `first`-`last` of the resource (206).
    | Satisfiable of first : int64 * last : int64
    /// A well-formed range that lies outside the resource (416).
    | Unsatisfiable

  let private tryParsePos (s : string) =
    match Int64.TryParse(s, NumberStyles.None, CultureInfo.InvariantCulture) with
    | true, v -> Some v
    | _ -> None

  /// Interprets a `Range` header value (RFC 9110 §14.1.2) for a resource of
  /// `total` bytes. Byte positions are inclusive, so `bytes=2-5` is four bytes.
  /// Open-ended (`bytes=5-`) and suffix (`bytes=-3`) ranges are supported;
  /// multiple ranges are not, and are answered with the full resource.
  let internal parseRange (input : string) (total : int64) =
    let input = input.Trim()
    let prefix = "bytes="
    if not (input.StartsWith(prefix, StringComparison.OrdinalIgnoreCase)) then NoRange
    else
      let spec = input.Substring(prefix.Length).Trim()
      if spec.Contains "," then NoRange
      else
        match spec.Split('-') with
        | [| ""; suffix |] ->
          match tryParsePos (suffix.Trim()) with
          | Some 0L -> Unsatisfiable
          | Some _ when total = 0L -> Unsatisfiable
          | Some n -> Satisfiable (max 0L (total - n), total - 1L)
          | None -> NoRange
        | [| first; last |] ->
          match tryParsePos (first.Trim()) with
          | None -> NoRange
          | Some first ->
            let last =
              match last.Trim() with
              | "" -> Some (Int64.MaxValue)
              | l -> tryParsePos l
            match last with
            | None -> NoRange
            | Some last when last < first -> NoRange
            | Some _ when first >= total -> Unsatisfiable
            | Some last -> Satisfiable (first, min last (total - 1L))
        | _ -> NoRange

  let internal rangeRequest (context : HttpContext) (total : int64) =
    match context.request.header "range" with
    | Choice1Of2 rangeValue -> parseRange rangeValue total
    | Choice2Of2 _ -> NoRange

  /// Whether a request's `If-Range` (RFC 9110 §13.1.5) still holds for a
  /// representation last modified at `lastModified` with entity tag `etag`:
  /// true without the header. An entity tag must match strongly (a weak tag
  /// never does); a date must equal the last modification, to the second.
  /// When it does not hold, the range is ignored and the whole representation
  /// is sent, so a resumed download never splices two versions together.
  let internal ifRangeHolds (context : HttpContext) (lastModified : DateTimeOffset) (etag : string option) =
    match context.request.header "if-range" with
    | Choice2Of2 _ -> true
    | Choice1Of2 value ->
      let value = value.Trim()
      if value.StartsWith "\"" || value.StartsWith "W/" then
        match etag with
        | Some e -> not (value.StartsWith "W/") && not (e.StartsWith "W/") && e = value
        | None -> false
      else
        match Parse.dateTimeOffset value with
        | Choice1Of2 date ->
          let lm = lastModified.ToUniversalTime()
          let lmSeconds = DateTimeOffset(lm.Year, lm.Month, lm.Day, lm.Hour, lm.Minute, lm.Second, TimeSpan.Zero)
          lmSeconds = date.ToUniversalTime()
        | Choice2Of2 _ -> false

  /// `rangeRequest`, ignoring the range when `If-Range` does not hold.
  let internal conditionalRangeRequest (context : HttpContext) (total : int64) (lastModified : DateTimeOffset) (etag : string option) =
    if ifRangeHolds context lastModified etag then rangeRequest context total
    else NoRange

module Files =

  open System
  open System.IO
  open System.Text

  open Successful
  open ServeResource
  open ContentRange

  /// <summary>
  /// Compute a weak ETag for the file at the given path from its length and
  /// last-write time. This is cheap (no file hashing), stable across processes,
  /// and invalidates automatically when the file is modified.
  /// </summary>
  let fileEtag (fileName : string) : string =
    let fi = FileInfo(fileName)
    sprintf "W/\"%x-%x\"" fi.Length fi.LastWriteTimeUtc.Ticks

  let sendFile fileName (compression : bool) (ctx : HttpContext) =
    let fs = new FileStream(fileName, FileMode.Open, FileAccess.Read, FileShare.ReadWrite) :> Stream
    let total = fs.Length
    let lastModified = DateTimeOffset(FileInfo(fileName).LastWriteTime)
    match conditionalRangeRequest ctx total lastModified (Some (fileEtag fileName)) with
    | Unsatisfiable ->
      fs.Dispose()
      let write (conn : Connection, _) = task {
        do! conn.asyncWriteLn ("Content-Range: bytes */" + total.ToString())
        do! conn.asyncWriteLn "Content-Length: 0\r\n"
        do! conn.flush ()
      }
      { ctx with
          response =
            { ctx.response with
                status = HTTP_416.status
                content = SocketTask write } }
      |> succeed
    | Satisfiable (first, last) ->
      // A partial response is never compressed: the range applies to the
      // file's bytes, and a compressed copy of a slice must not be cached as
      // the compressed copy of the whole file.
      let length = last - first + 1L
      let ranged = new Suave.Utils.RangedStream(fs, first, Some length, true) :> Stream
      let write (conn : Connection, _) = task {
        try
          do! conn.asyncWriteLn ("Content-Range: bytes " + first.ToString() + "-" + last.ToString() + "/" + total.ToString())
          do! conn.asyncWriteLn ("Content-Length: " + length.ToString() + "\r\n")
          do! conn.flush ()
          if ctx.request.``method`` <> HttpMethod.HEAD && length > 0L then
            do! transferStream conn ranged
        finally
          ranged.Dispose()
      }
      { ctx with
          response =
            { ctx.response with
                status = HTTP_206.status
                content = SocketTask write } }
      |> succeed
    | NoRange ->
      let write (conn : Connection, _) = task {
        let getLm = fun path -> FileInfo(path).LastWriteTime
        match! Compression.transformStream fileName fs getLm compression ctx.runtime.compressionFolder ctx with
        | Ok (encoding, fs) ->
          try
            match encoding with
            | Some n ->
              do! conn.asyncWriteLn (String.Concat [| "Content-Encoding: "; n.ToString() |])
            | None -> ()
            do! conn.asyncWriteLn ("Content-Length: " + (fs : Stream).Length.ToString() + "\r\n")
            do! conn.flush ()
            if ctx.request.``method`` <> HttpMethod.HEAD && fs.Length > 0L then
              do! transferStream conn fs
          finally
            fs.Dispose()
        | Result.Error error ->
          return failwithf "%A" error
      }
      { ctx with
          response =
            { ctx.response with
                status = HTTP_200.status
                content = SocketTask write } }
      |> succeed

  let file fileName : WebPart =
    resource
      fileName
      (File.Exists)
      (fun name -> new DateTimeOffset(FileInfo(name).LastWriteTime))
      (Path.GetExtension)
      (fun name -> Some (fileEtag name))
      sendFile

  /// Appends a trailing directory separator to `path` unless it already ends
  /// with one (which is the case for roots such as "/" or "C:\").
  let private withTrailingSeparator (path : string) =
    if path.EndsWith(string Path.DirectorySeparatorChar, StringComparison.Ordinal)
       || path.EndsWith(string Path.AltDirectorySeparatorChar, StringComparison.Ordinal) then
      path
    else
      path + string Path.DirectorySeparatorChar

  /// Removes any trailing directory separator from `path`, so that roots given
  /// as "/srv/app/" and "/srv/app" compare equal. Filesystem roots ("/", "C:\")
  /// are left untouched, since trimming those changes their meaning.
  let private trimTrailingSeparator (path : string) =
    let trimmed = path.TrimEnd([| Path.DirectorySeparatorChar; Path.AltDirectorySeparatorChar |])
    if trimmed.Length = 0 // "/" (and "\\" on Windows)
       || trimmed.EndsWith(":", StringComparison.Ordinal) // "C:\"
    then path
    else trimmed

  /// Like `resolvePath`, but answers `None` instead of throwing when the
  /// resolved path escapes the root.
  let tryResolvePath (rootPath : string) (fileName : string) =
    let fileName =
      if Path.DirectorySeparatorChar.Equals('/') then fileName
      else fileName.Replace('/', Path.DirectorySeparatorChar)
    // Canonicalise the root first: it may be relative, contain '.'/'..' segments
    // or a trailing separator, none of which can be compared against reliably.
    // The trailing separator is dropped as well, since Path.GetFullPath keeps it
    // and the resolved path for "." or "./" never has one.
    let rootPath = trimTrailingSeparator (Path.GetFullPath rootPath)
    let calculatedPath =
      Path.Combine(rootPath, fileName.TrimStart([| Path.DirectorySeparatorChar; Path.AltDirectorySeparatorChar |]))
      |> Path.GetFullPath
    // A plain StartsWith check on the root is not enough: a sibling directory
    // whose name merely has the root as a string prefix (root "/srv/app" and
    // "/srv/app-secret") would pass it. Require either an exact match with the
    // root, or a directory-separator boundary right after it.
    let isInsideRoot =
      String.Equals(calculatedPath, rootPath, StringComparison.Ordinal)
      || calculatedPath.StartsWith(withTrailingSeparator rootPath, StringComparison.Ordinal)
    if isInsideRoot then Some calculatedPath
    else None

  let resolvePath (rootPath : string) (fileName : string) =
    match tryResolvePath rootPath fileName with
    | Some path -> path
    | None ->
      // Neither the resolved path nor the root is included in the message: this
      // exception can surface in an error response, and would then disclose the
      // server's directory layout to whoever crafted the request.
      raise <| Exception("The requested path resolves outside of the root directory it is served from; refusing to serve it.")

  // The web parts below decline (`fail`) a path that escapes the root, exactly
  // as they decline a file that does not exist, rather than throwing: a request
  // such as `/../secret.txt` then gets the application's 404 instead of a 500.

  let browseFile rootPath fileName =
    fun ({request = r; runtime = q} as h) ->
      match tryResolvePath rootPath fileName with
      | Some path -> file path h
      | None -> fail

  let browseFileHome fileName =
    fun ({request = r; runtime = q} as h) ->
      browseFile q.homeDirectory fileName h

  let browse rootPath : WebPart =
    warbler (fun ctx ->
      match tryResolvePath rootPath ctx.request.path with
      | Some path -> file path
      | None -> never)

  let browseHome : WebPart =
    warbler (fun ctx -> browse ctx.runtime.homeDirectory)

  let dir rootPath (ctx : HttpContext) =
    let req = ctx.request

    match tryResolvePath rootPath req.path with
    | None -> fail
    | Some dirname ->
    let result = new StringBuilder()

    let filesize  (x : FileSystemInfo) =
      if x.Attributes.HasFlag FileAttributes.Directory then
        String.Format("{0,-14}",System.Net.WebUtility.HtmlEncode("<DIR>"))
      else
        String.Format("{0,14}", (new FileInfo(x.FullName)).Length)

    let formatdate (t : DateTime) =
      t.ToString("MM-dd-yy") + "  " + t.ToString("hh:mmtt")

    let buildLine (x : FileSystemInfo) =
      result.Append(x.LastWriteTime.ToString() + "       " + filesize(x) + " " + System.Net.WebUtility.HtmlEncode x.Name + "<br/>\n")
      |> ignore

    if Directory.Exists dirname then
      let di = new DirectoryInfo(dirname)
      // Dot-files (`.env`, `.git`) are left out of the listing.
      di.GetFileSystemInfos()
      |> Array.filter (fun x -> not (x.Name.StartsWith '.'))
      |> Array.sortBy (fun x -> x.Name)
      |> Array.iter buildLine
      OK (result.ToString()) ctx
    else fail

  let dirHome ctx =
    dir ctx.runtime.homeDirectory ctx

module Embedded =

  open System
  open System.IO
  open System.Reflection
  open System.Xml
  open System.Xml.Linq

  open Suave.Utils.Option.Operators

  open ServeResource

  let defaultSourceAssembly =
    if Assembly.GetEntryAssembly() = null
    then Assembly.GetCallingAssembly()
    else Assembly.GetEntryAssembly()

  let resources (assembly : Assembly) =
    assembly.GetManifestResourceNames()

  [<System.Diagnostics.CodeAnalysis.UnconditionalSuppressMessage(
    "SingleFile", "IL3000",
    Justification = "The Assembly.Location empty-string case is explicitly handled and falls back to the process start time.")>]
  let lastModified (assembly : Assembly) =
    // Assembly.Location might not be available, such as in single-file deployments.
    if String.IsNullOrEmpty assembly.Location then
      Diagnostics.Process.GetCurrentProcess().StartTime
    else
      FileInfo(assembly.Location).CreationTime

  let sendResource (source : Assembly)
                    resourceName
                    (compression : bool)
                    (ctx : HttpContext) =
    let writeResource name (conn:Connection, _) = task {
      let fs = source.GetManifestResourceStream(name)
      let getLm = fun _ -> lastModified source
      match! Compression.transformStream name fs getLm compression ctx.runtime.compressionFolder ctx with
      | Ok (encoding,fs) ->
        match encoding with
        | Some n ->
          do! conn.asyncWriteLn (String.Concat [| "Content-Encoding: "; n.ToString() |])
          do! conn.asyncWriteLn ("Content-Length: " + (fs: Stream).Length.ToString() + "\r\n")
          do! conn.flush()
          if ctx.request.``method`` <> HttpMethod.HEAD && fs.Length > 0L then
            do! transferStream conn fs
          fs.Dispose()
          return ()
        | None ->
          do! conn.asyncWriteLn ("Content-Length: " + (fs: Stream).Length.ToString() + "\r\n")
          do! conn.flush ()
          if ctx.request.``method`` <> HttpMethod.HEAD && fs.Length > 0L then
            do! transferStream conn fs
          fs.Dispose()
          return ()
      | Result.Error error ->
        return failwith "error"
    }
    { ctx with
        response =
          { ctx.response with
              status = HTTP_200.status
              content = SocketTask (writeResource resourceName) }}
    |> succeed

  let sendResourceFromDefaultAssembly resourceName compression =
    sendResource defaultSourceAssembly resourceName compression

  let resource source name =
    resource
      name
      (fun name -> resources source |> Array.exists ((=) name))
      (fun _ -> new DateTimeOffset(lastModified source))
      (Path.GetExtension)
      (fun _ -> None)
      (sendResource source)

  let resourceFromDefaultAssembly name =
    resource defaultSourceAssembly name

  let browse source =
    warbler (fun ctx -> resource source (ctx.request.path.TrimStart [|'/'|]))

  let browseDefaultAsssembly =
    browse defaultSourceAssembly

  [<Literal>]
  let defaultManifestFile = "Microsoft.Extensions.FileProviders.Embedded.Manifest.xml"

  // Reference: https://github.com/dotnet/aspnetcore/blob/HEAD/src/FileProviders/Embedded/src/Manifest/ManifestParser.cs
  let browseManifest (source: Assembly) manifestFile root =
    let getElements (container: XContainer) = container.Elements()

    let ensureElement (name: string) (container: XContainer) =
      match container.Element name with
      | null -> invalidOp $"Invalid manifest format. Missing '{name}' element name"
      | elem -> elem

    let ensureText (element: XElement) =
      if Seq.isEmpty(getElements element)
        && not element.IsEmpty
        && element.Nodes() |> Seq.length |> (=) 1
        && element.FirstNode.NodeType = XmlNodeType.Text
      then
        element.Value
      else
        invalidOp $"Invalid manifest format. '{element.Name.LocalName}' must contain a text value. '{element.Value}'"

    let ensureName (element: XElement) =
      let value = element.Attribute "Name" |> Option.ofObj >>= (fun a -> Option.ofObj a.Value)
      match value with
      | None -> invalidOp $"Invalid manifest format. '{element.Name}' must contain a 'Name' attribute."
      | Some name -> name

    let getResourcePath = ensureElement "ResourcePath" >> ensureText

    let manifestFile = defaultArg manifestFile defaultManifestFile

    let manifest =
      manifestFile
      |> source.GetManifestResourceStream
      |> Option.ofObj
      |> Option.map XDocument.Load
      |> Option.defaultWith (fun () ->
           invalidOp
             $"Could not load the embedded file manifest '{manifestFile}' for assembly '{source.GetName().Name}'.")
      |> ensureElement "Manifest"

    let version =
      manifest
      |> ensureElement "ManifestVersion"
      |> ensureText

    if not (String.equalsConstantTime "1.0" version) then
      invalidOp $"The embedded file manifest '{manifestFile}' for assembly '{source.GetName().Name}'" +
        $"specifies an unsupported file format version: '{version}'."
      |> ignore

    let filesystem = ensureElement "FileSystem" manifest

    let rec buildMapping prefix mapping (element: XElement) =
      let path = prefix + (ensureName element)
      match element.Name.LocalName with
      | "File" -> Map.add path (getResourcePath element) mapping
      | "Directory" -> mapElement element (path + "/") mapping
      | invalidNode ->
        invalidOp $"Invalid manifest format. Expected a 'File' or a 'Directory' node. Got '{invalidNode}' instead."

    and mapElement element prefix mapping =
      element |> getElements |> Seq.fold (buildMapping prefix) mapping

    let resourceMapping = mapElement filesystem "" Map.empty

    let resolveResource reqPath =
      let path = [root; String.trimc '/' <!> Some reqPath] |> Seq.choose id |> String.concat "/"
      Map.tryFind path resourceMapping

    request (fun r ->
      match resolveResource r.path with
      | Some name -> resource source name
      | None -> never)

  let browseDefaultAsssemblyManifest manifestFile root = browseManifest defaultSourceAssembly manifestFile root

// See www.w3.org/TR/eventsource/#event-stream-interpretation
module EventSource =
  open System
  open Suave
  open Suave.Sockets.Control
  open Suave.Sockets.Connection
  open System.Text

  [<Literal>]
  let private ES_EOL = "\n"

  let private ES_EOL_S = Memory<_>(Encoding.UTF8.GetBytes ES_EOL, 0, 1)

  let asyncWrite (out : Connection) (data : string) =
    out.asyncWriteBytes (Encoding.UTF8.GetBytes data)

  let (<<.) (out : Connection) (data : string) =
    out.asyncWriteBytes (Encoding.UTF8.GetBytes data)

  let dispatch (out : Connection) =
    task {
      let! r = out.transport.write ES_EOL_S
      match r with
      | Ok () -> return ()
      | Result.Error e -> return raise (SocketWriteException e)
    }

  /// Remove CR and LF, which would end the field and start a new one.
  let private singleLine (value : string) =
    if isNull value then ""
    elif value.IndexOfAny [| '\r'; '\n' |] < 0 then value
    else value.Replace("\r", "").Replace("\n", "")

  let private eolSeparators = [| "\r\n"; "\n"; "\r" |]

  /// One `data:` line per line of the value, so that line breaks in the value
  /// cannot end the event or inject other fields.
  let private dataLines (value : string) =
    let value = if isNull value then "" else value
    let sb = StringBuilder()
    for line in value.Split(eolSeparators, StringSplitOptions.None) do
      sb.Append("data: ").Append(line).Append(ES_EOL) |> ignore
    sb.ToString()

  let comment (out : Connection) (cmt : string) =
    out <<. ": " + singleLine cmt + ES_EOL

  let eventType (out : Connection) (eventType : string) =
    out <<. "event: " + singleLine eventType + ES_EOL

  let data (out : Connection) (data : string) =
    out <<. dataLines data

  let esId (out : Connection) (lastEventId : string) =
    out <<. "id: " + singleLine lastEventId + ES_EOL

  let retry (out : Connection) (retry : uint32) =
    out <<. "retry: " + (string retry) + ES_EOL

  type Message =
    { /// The event ID to set the EventSource object's last event ID value.
      id       : string
      /// The data field for the message. When the EventSource receives multiple consecutive lines that begin with data:, it will concatenate them, inserting a newline character between each one. Trailing newlines are removed.
      data     : string
      /// The event's type. If this is specified, an event will be dispatched on the browser to the listener for the specified event name; the web site source code should use addEventListener() to listen for named events. The onmessage handler is called if no event name is specified for a message.
      ``type`` : string option }

    /// Create a new EventSource Message
    static member create id data =
      { id = id; data = data; ``type`` = None }

    static member createType id data typ =
      { id = id; data = data; ``type`` = Some typ }

  let private formatMessage (msg : Message) =
    let typ =
      match msg.``type`` with
      | Some x -> "event: " + singleLine x + ES_EOL
      | None -> ""
    "id: " + singleLine msg.id + ES_EOL + typ + dataLines msg.data + ES_EOL

  let trySend (out : Connection) (msg : Message) =
    out.tryWriteBytes (Encoding.UTF8.GetBytes (formatMessage msg))

  let send (out : Connection) (msg : Message) =
    out.asyncWriteBytes (Encoding.UTF8.GetBytes (formatMessage msg))

  let tryComment (out : Connection) (cmt : string) =
    out.tryWriteBytes (Encoding.UTF8.GetBytes (": " + singleLine cmt + ES_EOL))

  let private handShakeAux f (out : Connection, _) =
    task {
      do! out.asyncWriteLn "" // newline after headers
      do! out.flush() // must flush lines buffer before using asyncWriteBytes

      // Buggy Internet Explorer; 2kB of comment padding for IE
      do! comment out (String.replicate 2000 " ")
      do! retry out 2000u
      // Mark the connection as long-lived (SSE) so that the health checker does
      // not close it once it exceeds the maximum connection age
      out.isLongLived <- true
      try
        // Call f out as a separate awaited step (avoid piping or complex composition)
        do! f out
      finally
        // The event stream is over; the connection is an ordinary one again
        out.isLongLived <- false
      return ()
    }

  let handShake (fCont: Connection -> Task<unit>) (ctx : HttpContext) =
    let has name = ctx.response.headers |> List.exists (fun (k, _) -> String.equalsOrdinalCI k name)
    let optional name value headers = if has name then headers else (name, value) :: headers
    let headers =
      ctx.response.headers
      |> List.filter (fun (k, _) -> not (String.equalsOrdinalCI k "Content-Type"))
      // http://wiki.nginx.org/X-accel#X-Accel-Buffering – hard to find
      // also see http://wiki.nginx.org/HttpProxyModule#proxy_buffering
      |> optional "X-Accel-Buffering" "no"
      |> optional "Cache-Control" "no-cache"
    { ctx with
        response =
          { ctx.response with
              status = HTTP_200.status
              headers = ("Content-Type", "text/event-stream; charset=utf-8") :: headers
              content = SocketTask (handShakeAux fCont)
          }
    }
    |> succeed

module TransferEncoding =
  open Suave
  open Suave.Sockets.Control

  let chunked (asyncWriteChunks: Connection -> System.Threading.Tasks.Task<unit>) (ctx : HttpContext) =
    let task (conn:Connection,_) = task {
      do! conn.asyncWriteLn ""
      // Send the headers now, so writers may go straight to conn.transport
      let! r = conn.tryFlush ()
      match r with
      | Ok () -> do! asyncWriteChunks conn
      | Result.Error e -> raise (SocketWriteException e)
    }
    // A fresh response is a 404 until something sets a status; a chunked
    // response composed without one is meant to succeed.
    let status =
      if ctx.response.status.code = HTTP_404.status.code then HTTP_200.status
      else ctx.response.status
    { ctx with
        response =
          {
            ctx.response with
              status = status
              headers = ("Transfer-Encoding", "chunked") :: ctx.response.headers
              writePreamble = true
              content = SocketTask task
          }
    }
    |> succeed

module Control =

  open System.Collections.Generic

  let CLOSE (ctx : HttpContext) =
    { ctx with
        response =
          { ctx.response with
              content = NullContent
              writePreamble = false
          }
        request =
          { ctx.request with
              headers = List<_>([ "connection", "close" ])
          }
    }
    |> succeed

module CORS =

  open Successful

  [<Literal>]
  let Origin = "Origin"

  [<Literal>]
  let AccessControlRequestMethod = "Access-Control-Request-Method"

  [<Literal>]
  let AccessControlRequestHeaders = "Access-Control-Request-Headers"
  [<Literal>]
  let AccessControlAllowOrigin = "Access-Control-Allow-Origin"

  [<Literal>]
  let AccessControlAllowMethods = "Access-Control-Allow-Methods"

  [<Literal>]
  let AccessControlAllowHeaders = "Access-Control-Allow-Headers"
  [<Literal>]
  let AccessControlAllowCredentials = "Access-Control-Allow-Credentials"

  [<Literal>]
  let AccessControlExposeHeaders = "Access-Control-Expose-Headers"
  [<Literal>]
  let AccessControlMaxAge = "Access-Control-Max-Age"

  [<RequireQualifiedAccess>]
  type InclusiveOption<'T> =
    | None
    | Some of 'T
    | All

  /// The configuration values for CORS
  type CORSConfig =
    { /// The list of allowed Uri(s) for requests.
      allowedUris             : InclusiveOption<string list>

      /// The list of allowed HttpMethods for the request.
      allowedMethods          : InclusiveOption<HttpMethod list>

      /// Allow cookies? This is sent in the AccessControlAllowCredentials header.
      allowCookies            : bool

      /// The list of response headers exposed to client. This is sent in AccessControlExposeHeaders header.
      exposeHeaders           : InclusiveOption<string list>

      /// Max age in seconds the user agent is allowed to cache the result of the request.
      maxAge                  : int option }

  let private isAllowedOrigin config (value : string) =
    match config.allowedUris with
    | InclusiveOption.All ->
      true

    | InclusiveOption.None ->
      false

    | InclusiveOption.Some uris ->
      uris
      |> List.exists (String.equalsCaseInsensitive value)

  let private setMaxAgeHeader config =
    match config.maxAge with
    | None ->
      succeed

    | Some age ->
      Writers.setHeader AccessControlMaxAge (age.ToString())

  let private setAllowCredentialsHeader config =
    if config.allowCookies then
        Writers.setHeader AccessControlAllowCredentials "true"
    else
        succeed

  let private setAllowMethodsHeader config value =
    match config.allowedMethods with
    | InclusiveOption.None ->
      succeed

    | InclusiveOption.All ->
      Writers.setHeader AccessControlAllowMethods "*"

    | InclusiveOption.Some (m :: ms) ->
      let exists = m.ToString() = value || List.exists (fun m -> m.ToString() = value) ms
      if exists then
        let header = (m :: ms) |> Seq.map (fun i -> i.ToString()) |> String.concat ", "
        Writers.setHeader AccessControlAllowMethods header
      else
        succeed

    | InclusiveOption.Some ([]) ->
      succeed

  let private setAllowOriginHeader value =
    Writers.setHeader AccessControlAllowOrigin value

  let private setExposeHeadersHeader config =
    match config.exposeHeaders with
    | InclusiveOption.None
    | InclusiveOption.Some [] ->
      succeed
    | InclusiveOption.All ->
      Writers.setHeader AccessControlExposeHeaders "*"
    | InclusiveOption.Some hs ->
      let header = hs |> String.concat(", ")
      Writers.setHeader AccessControlExposeHeaders header

  /// Responses differ by request Origin, so caches must key on it
  let private setVaryOrigin : WebPart =
    Writers.setHeaderValue "Vary" Origin

  /// Origin and Access-Control-Request-Method of a preflight request
  let private (|Preflight|_|) (req : HttpRequest) =
    match req.``method`` with
    | HttpMethod.OPTIONS ->
      match req.header (Origin.ToLowerInvariant()), req.header (AccessControlRequestMethod.ToLowerInvariant()) with
      | Choice1Of2 originValue, Choice1Of2 requestMethodHeaderValue ->
        Some (originValue, requestMethodHeaderValue)
      | _ ->
        None
    | _ ->
      None

  /// Adds the preflight response headers (when the origin is allowed) and
  /// answers with 204 No Content.
  let private preflightResponse config (req : HttpRequest) originValue requestMethodHeaderValue : WebPart =
    // Does the request have an Access-Control-Request-Headers header? If so, validate. If not, proceed.
    let setAccessControlRequestHeaders =
      match Headers.getAll req.headers (AccessControlRequestHeaders.ToLowerInvariant()) with
      | Choice1Of2 list ->
        Writers.setHeader AccessControlAllowHeaders (list |> String.concat ", ")
      | Choice2Of2 _ ->
        succeed

    if isAllowedOrigin config originValue then
      setVaryOrigin
      >=> setAllowMethodsHeader config requestMethodHeaderValue
      >=> setAccessControlRequestHeaders
      >=> setMaxAgeHeader config
      >=> setAllowCredentialsHeader config
      >=> setAllowOriginHeader originValue
      >=> NO_CONTENT
    else
      setVaryOrigin >=> NO_CONTENT

  let cors (config : CORSConfig) : WebPart =
    fun (ctx : HttpContext) ->
      let req = ctx.request
      match req.header (Origin.ToLowerInvariant()) with
      | Choice1Of2 originValue -> // CORS request
        let allowedOrigin = isAllowedOrigin config originValue
        match req.``method`` with
        | HttpMethod.OPTIONS ->
          match req.header (AccessControlRequestMethod.ToLowerInvariant()) with
          | Choice1Of2 requestMethodHeaderValue -> // Preflight request
            if allowedOrigin then
              preflightResponse config req originValue requestMethodHeaderValue ctx
            else
              setVaryOrigin ctx

          | Choice2Of2 _ ->
            setVaryOrigin ctx

        | _ ->
          if allowedOrigin then
            let composed =
              setVaryOrigin
              >=> setExposeHeadersHeader config
              >=> setAllowCredentialsHeader config
              >=> setAllowOriginHeader originValue
              >=> setAllowMethodsHeader config "*"
            composed ctx
          else
            setVaryOrigin ctx // No CORS headers will be sent. Browser will deny.

      | Choice2Of2 _ ->
        setVaryOrigin ctx // Not a CORS request

  let corsPreflight (config : CORSConfig) : WebPart =
    fun (ctx : HttpContext) ->
      match ctx.request with
      | Preflight (originValue, requestMethodHeaderValue) ->
        preflightResponse config ctx.request originValue requestMethodHeaderValue ctx
      | _ ->
        fail

  let withCORS (config : CORSConfig) (webPart : WebPart) : WebPart =
    fun (ctx : HttpContext) ->
      match ctx.request with
      | Preflight _ ->
        corsPreflight config ctx
      | _ ->
        (cors config >=> webPart) ctx

  let defaultCORSConfig =
    { allowedUris           = InclusiveOption.All
      allowedMethods        = InclusiveOption.All
      allowCookies          = false
      exposeHeaders         = InclusiveOption.None
      maxAge                = None }
