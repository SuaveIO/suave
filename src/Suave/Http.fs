namespace Suave

[<AutoOpen>]
module Http =

  open System
  open System.Collections.Generic
  open System.Net
  open System.Text
  open Suave.Utils
  open Suave.Sockets

  [<RequireQualifiedAccess>]
  type HttpMethod =
    | GET
    | POST
    | DELETE
    | PUT
    | HEAD
    | CONNECT
    | PATCH
    | TRACE
    | OPTIONS
    | OTHER of string

    override x.ToString() =
      match x with
      | GET     -> "GET"
      | POST    -> "POST"
      | DELETE  -> "DELETE"
      | PUT     -> "PUT"
      | HEAD    -> "HEAD"
      | CONNECT -> "CONNECT"
      | PATCH   -> "PATCH"
      | TRACE   -> "TRACE"
      | OPTIONS -> "OPTIONS"
      | OTHER s -> s

  [<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
  module HttpMethod =

    let parse (methodString:string) =
      match methodString.ToUpperInvariant() with
        | "GET"     -> HttpMethod.GET
        | "POST"    -> HttpMethod.POST
        | "DELETE"  -> HttpMethod.DELETE
        | "PUT"     -> HttpMethod.PUT
        | "HEAD"    -> HttpMethod.HEAD
        | "CONNECT" -> HttpMethod.CONNECT
        | "PATCH"   -> HttpMethod.PATCH
        | "TRACE"   -> HttpMethod.TRACE
        | "OPTIONS" -> HttpMethod.OPTIONS
        | s         -> HttpMethod.OTHER s

  type HttpStatus =
    { code   : int
      reason : string
    }

  type HttpCode =
    | HTTP_100 | HTTP_101
    | HTTP_200 | HTTP_201 | HTTP_202 | HTTP_203 | HTTP_204 | HTTP_205 | HTTP_206
    | HTTP_300 | HTTP_301 | HTTP_302 | HTTP_303 | HTTP_304 | HTTP_305 | HTTP_306
    | HTTP_307 | HTTP_400 | HTTP_401 | HTTP_402 | HTTP_403 | HTTP_404 | HTTP_405
    | HTTP_406 | HTTP_407 | HTTP_408 | HTTP_409 | HTTP_410 | HTTP_411 | HTTP_412
    | HTTP_413 | HTTP_422 | HTTP_426 | HTTP_428 | HTTP_429 | HTTP_414 | HTTP_415
    | HTTP_416 | HTTP_417 | HTTP_451 | HTTP_500 | HTTP_501 | HTTP_502 | HTTP_503
    | HTTP_504 | HTTP_505

    member x.code =
      match x with
      | HTTP_100 -> 100 | HTTP_101 -> 101 | HTTP_200 -> 200 | HTTP_201 -> 201
      | HTTP_202 -> 202 | HTTP_203 -> 203 | HTTP_204 -> 204 | HTTP_205 -> 205
      | HTTP_206 -> 206 | HTTP_300 -> 300 | HTTP_301 -> 301 | HTTP_302 -> 302
      | HTTP_303 -> 303 | HTTP_304 -> 304 | HTTP_305 -> 305 | HTTP_306 -> 306
      | HTTP_307 -> 307 | HTTP_400 -> 400 | HTTP_401 -> 401 | HTTP_402 -> 402
      | HTTP_403 -> 403 | HTTP_404 -> 404 | HTTP_405 -> 405 | HTTP_406 -> 406
      | HTTP_407 -> 407 | HTTP_408 -> 408 | HTTP_409 -> 409 | HTTP_410 -> 410
      | HTTP_411 -> 411 | HTTP_412 -> 412 | HTTP_413 -> 413 | HTTP_414 -> 414
      | HTTP_415 -> 415 | HTTP_416 -> 416 | HTTP_417 -> 417 | HTTP_422 -> 422
      | HTTP_426 -> 426 | HTTP_428 -> 428 | HTTP_429 -> 429 | HTTP_451 -> 451
      | HTTP_500 -> 500 | HTTP_501 -> 501 | HTTP_502 -> 502 | HTTP_503 -> 503
      | HTTP_504 -> 504 | HTTP_505 -> 505

    member x.reason =
      match x with
      | HTTP_100 -> "Continue"
      | HTTP_101 -> "Switching Protocols"
      | HTTP_200 -> "OK"
      | HTTP_201 -> "Created"
      | HTTP_202 -> "Accepted"
      | HTTP_203 -> "Non-Authoritative Information"
      | HTTP_204 -> "No Content"
      | HTTP_205 -> "Reset Content"
      | HTTP_206 -> "Partial Content"
      | HTTP_300 -> "Multiple Choices"
      | HTTP_301 -> "Moved Permanently"
      | HTTP_302 -> "Found"
      | HTTP_303 -> "See Other"
      | HTTP_304 -> "Not Modified"
      | HTTP_305 -> "Use Proxy"
      | HTTP_306 -> "Unused"
      | HTTP_307 -> "Temporary Redirect"
      | HTTP_400 -> "Bad Request"
      | HTTP_401 -> "Unauthorized"
      | HTTP_402 -> "Payment Required"
      | HTTP_403 -> "Forbidden"
      | HTTP_404 -> "Not Found"
      | HTTP_405 -> "Method Not Allowed"
      | HTTP_406 -> "Not Acceptable"
      | HTTP_407 -> "Proxy Authentication Required"
      | HTTP_408 -> "Request Timeout"
      | HTTP_409 -> "Conflict"
      | HTTP_410 -> "Gone"
      | HTTP_411 -> "Length Required"
      | HTTP_412 -> "Precondition Failed"
      | HTTP_413 -> "Request Entity Too Large"
      | HTTP_414 -> "Request-URI Too Long"
      | HTTP_415 -> "Unsupported Media Type"
      | HTTP_416 -> "Requested Range Not Satisfiable"
      | HTTP_417 -> "Expectation Failed"
      | HTTP_422 -> "Unprocessable Entity"
      | HTTP_426 -> "Upgrade Required"
      | HTTP_428 -> "Precondition Required"
      | HTTP_429 -> "Too Many Requests"
      | HTTP_451 -> "Unavailable For Legal Reasons"
      | HTTP_500 -> "Internal Server Error"
      | HTTP_501 -> "Not Implemented"
      | HTTP_502 -> "Bad Gateway"
      | HTTP_503 -> "Service Unavailable"
      | HTTP_504 -> "Gateway Timeout"
      | HTTP_505 -> "HTTP Version Not Supported"

    member x.message =
      match x with
      | HTTP_100 -> "Request received, please continue"
      | HTTP_101 -> "Switching to new protocol; obey Upgrade header"
      | HTTP_200 -> "Request fulfilled, document follows"
      | HTTP_201 -> "Document created, URL follows"
      | HTTP_202 -> "Request accepted, processing continues off-line"
      | HTTP_203 -> "Request fulfilled from cache"
      | HTTP_204 -> "Request fulfilled, nothing follows"
      | HTTP_205 -> "Clear input form for further input."
      | HTTP_206 -> "Partial content follows."
      | HTTP_300 -> "Object has several resources -- see URI list"
      | HTTP_301 -> "Object moved permanently -- see URI list"
      | HTTP_302 -> "Object moved temporarily -- see URI list"
      | HTTP_303 -> "Object moved -- see Method and URL list"
      | HTTP_304 -> "Document has not changed since given time"
      | HTTP_305 -> "You must use proxy specified in Location to access this resource."
      | HTTP_306 -> "Unused is a proposed extension to the HTTP/1.1 specification that is not fully specified."
      | HTTP_307 -> "Object moved temporarily -- see URI list"
      | HTTP_400 -> "Bad request syntax or unsupported method"
      | HTTP_401 -> "No permission -- see authorization schemes"
      | HTTP_402 -> "No payment -- see charging schemes"
      | HTTP_403 -> "Request forbidden -- authorization will not help"
      | HTTP_404 -> "Nothing matches the given URI"
      | HTTP_405 -> "Specified method is invalid for this resource."
      | HTTP_406 -> "URI not available in preferred format."
      | HTTP_407 -> "You must authenticate with this proxy before proceeding."
      | HTTP_408 -> "Request timed out; try again later."
      | HTTP_409 -> "Request conflict."
      | HTTP_410 -> "URI no longer exists and has been permanently removed."
      | HTTP_411 -> "Client must specify Content-Length."
      | HTTP_412 -> "Precondition in headers is false."
      | HTTP_413 -> "Entity is too large."
      | HTTP_414 -> "URI is too long."
      | HTTP_415 -> "Entity body in unsupported format."
      | HTTP_416 -> "Cannot satisfy request range."
      | HTTP_417 -> "Expect condition could not be satisfied."
      | HTTP_422 -> "The entity sent to the server was invalid."
      | HTTP_426 -> "Upgrade Required indicates that the client should switch to a different protocol such as TLS/1.0."
      | HTTP_428 -> "You should verify the server accepts the request before sending it."
      | HTTP_429 -> "Request rate too high, chill out please."
      | HTTP_451 -> "The server is subject to legal restrictions which prevent it servicing the request"
      | HTTP_500 -> "Server got itself in trouble"
      | HTTP_501 -> "Server does not support this operation"
      | HTTP_502 -> "Invalid responses from another server/proxy."
      | HTTP_503 -> "The server cannot process the request due to a high load"
      | HTTP_504 -> "The gateway server did not receive a timely response"
      | HTTP_505 -> "Cannot fulfill request."

    member x.describe () =
       x.code.ToString()  + " " + x.reason + ": " + x.message

    member x.status = { code = x.code; reason = x.reason }

    static member tryParse (code : int) =
      match code with
      | 100 -> Choice1Of2 HTTP_100 | 101 -> Choice1Of2 HTTP_101
      | 200 -> Choice1Of2 HTTP_200 | 201 -> Choice1Of2 HTTP_201
      | 202 -> Choice1Of2 HTTP_202 | 203 -> Choice1Of2 HTTP_203
      | 204 -> Choice1Of2 HTTP_204 | 205 -> Choice1Of2 HTTP_205
      | 206 -> Choice1Of2 HTTP_206
      | 300 -> Choice1Of2 HTTP_300 | 301 -> Choice1Of2 HTTP_301
      | 302 -> Choice1Of2 HTTP_302 | 303 -> Choice1Of2 HTTP_303
      | 304 -> Choice1Of2 HTTP_304 | 305 -> Choice1Of2 HTTP_305
      | 306 -> Choice1Of2 HTTP_306 | 307 -> Choice1Of2 HTTP_307
      | 400 -> Choice1Of2 HTTP_400 | 401 -> Choice1Of2 HTTP_401
      | 402 -> Choice1Of2 HTTP_402 | 403 -> Choice1Of2 HTTP_403
      | 404 -> Choice1Of2 HTTP_404 | 405 -> Choice1Of2 HTTP_405
      | 406 -> Choice1Of2 HTTP_406 | 407 -> Choice1Of2 HTTP_407
      | 408 -> Choice1Of2 HTTP_408 | 409 -> Choice1Of2 HTTP_409
      | 410 -> Choice1Of2 HTTP_410 | 411 -> Choice1Of2 HTTP_411
      | 412 -> Choice1Of2 HTTP_412 | 413 -> Choice1Of2 HTTP_413
      | 414 -> Choice1Of2 HTTP_414 | 415 -> Choice1Of2 HTTP_415
      | 416 -> Choice1Of2 HTTP_416 | 417 -> Choice1Of2 HTTP_417
      | 422 -> Choice1Of2 HTTP_422 | 426 -> Choice1Of2 HTTP_426
      | 428 -> Choice1Of2 HTTP_428 | 429 -> Choice1Of2 HTTP_429
      | 451 -> Choice1Of2 HTTP_451
      | 500 -> Choice1Of2 HTTP_500 | 501 -> Choice1Of2 HTTP_501
      | 502 -> Choice1Of2 HTTP_502 | 503 -> Choice1Of2 HTTP_503
      | 504 -> Choice1Of2 HTTP_504 | 505 -> Choice1Of2 HTTP_505
      | _ ->
        Choice2Of2 ("Couldn't convert " + code.ToString() + " to HttpCode. Please send a PR to https://github.com/suaveio/suave if you want it")

  type SameSite =
      | Strict
      | Lax

  type HttpCookie =
    { name     : string
      value    : string
      expires  : DateTimeOffset option
      path     : string option
      domain   : string option
      secure   : bool
      httpOnly : bool
      sameSite : SameSite option }

  [<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
  module HttpCookie =

    let create name value expires path domain secure httpOnly sameSite =
      { name      = name
        value     = value
        expires   = expires
        path      = path
        domain    = domain
        secure    = secure
        httpOnly = httpOnly
        sameSite = sameSite }

    let createKV name value =
      { name      = name
        value     = value
        expires   = None
        path      = Some "/"
        domain    = None
        secure    = false
        httpOnly = true
        sameSite = None }

    let empty = createKV "" ""

    let toHeader (cookie : HttpCookie) =
      let sb = Globals.StringBuilderPool.Get()
      try
        // Build cookie header without string concatenation
        sb.Append(cookie.name : string) |> ignore
        sb.Append('=') |> ignore
        sb.Append(cookie.value : string) |> ignore
        
        let appSemi (value : string) =
          sb.Append(';') |> ignore
          sb.Append(value : string) |> ignore
        
        let appKeyValue (k : string) (value : string) =
          sb.Append(';') |> ignore
          sb.Append(k : string) |> ignore
          sb.Append('=') |> ignore
          sb.Append(value : string) |> ignore
        
        cookie.domain  |> Option.iter (appKeyValue "Domain")
        cookie.path    |> Option.iter (appKeyValue "Path")
        cookie.expires |> Option.iter (fun i -> appKeyValue "Expires" (i.ToString("R")))
        
        if cookie.httpOnly then appSemi "HttpOnly"
        if cookie.secure then appSemi "Secure"
        
        match cookie.sameSite with
        | Some Strict -> appKeyValue "SameSite" "Strict"
        | Some Lax -> appKeyValue "SameSite" "Lax"
        | None -> ()
        
        sb.ToString()
      finally
        Globals.StringBuilderPool.Return(sb)

  type [<Struct>] HttpRequest =
    { httpVersion     : string
      binding         : HttpBinding
      rawPath         : string
      rawHost         : string
      rawMethod       : string
      headers         : List<(string * string)>
      rawForm         : byte []
      rawQuery        : string
      files           : List<HttpUpload>
      multiPartFields : List<(string * string)> }

    member x.url = x.binding.uri x.rawPath x.rawQuery

    member x.query =
      Parsing.parseQuery x.rawQuery

    member x.queryParam (key : string) =
      getFirstOpt x.query key

    member x.queryParamOpt (key : string) =
      x.query |> List.tryFind (fst >> (=) key)

    member x.queryFlag flag =
      match x.queryParamOpt flag with
      | None -> false // no flag
      | Some (_, None) -> true // flag with no value (means true)
      | Some (_, Some value) -> // flag with some value
        match bool.TryParse value with
        | true, res -> res // parsed bool to `res`
        | false, _ -> false // couldn't parse boo

    member x.header key =
      // Field names are case-insensitive (RFC 2616 section 4.2)
      getFirstOrdinalIgnoreCase x.headers key

    /// Like `header`, but returns null for a missing header instead of allocating
    /// an error message.
    member internal x.headerOrNull key =
      tryGetFirstWithComparison StringComparison.OrdinalIgnoreCase x.headers key

    member x.form =
      Parsing.parseData (ASCII.toString x.rawForm)

    member x.formData (key : string) =
      getFirstOpt x.form key

    member x.fieldData (key : string) =
      getFirst x.multiPartFields key

    member this.Item
      with get(key) =

        let inline (>>=) f1 f2 x =
          match f1 x with
          | Some x' -> Some x'
          | None -> f2 x

        let params' =
          (tryGetChoice1 this.queryParam)
            >>= (tryGetChoice1 this.formData)
            >>= (tryGetChoice1 <| getFirst this.multiPartFields)

        params' key

    member x.clientHost trustProxy sources : string =
      if trustProxy then
        let y = x //
        sources
        |> List.fold (fun state source ->
          state |> Choice.bindSnd (fun _ -> y.header source))
          (Choice2Of2 "")
        |> Choice.orDefault x.host
      else
        x.host

    member x.clientHostTrustProxy =
      x.clientHost true [ "x-forwarded-host" ]

    member x.path =
      // Only '%' escapes are decoded: '+' means a space in a form-encoded
      // query, not in a path (RFC 3986), so `/c++` stays `/c++`.
      if x.rawPath.IndexOf '%' < 0 then x.rawPath
      else System.Uri.UnescapeDataString x.rawPath

    member x.method = HttpMethod.parse x.rawMethod

    member x.host =
      // An IPv6 literal is bracketed and full of colons (`[::1]:8080`): the
      // port, if any, follows the closing bracket.
      if x.rawHost.StartsWith '[' then
        match x.rawHost.IndexOf ']' with
        | -1 -> x.rawHost
        | close -> x.rawHost.Substring(0, close + 1)
      else
        let indexOfColon = x.rawHost.LastIndexOf(':')
        if indexOfColon = -1 then
          x.rawHost
        else
          x.rawHost.Substring(0, indexOfColon)

  [<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
  module HttpRequest =

    let empty =
      { httpVersion     = "HTTP/1.1"
        rawPath = "/"
        binding = { scheme = HTTP; socketBinding = SocketBinding.create IPAddress.Any 8080us }
        rawHost            = "localhost"
        rawMethod     = "GET"
        headers         = List<_>()
        rawForm         = Array.empty
        rawQuery        = ""
        files           = List<_>()
        multiPartFields = List<_>()
        }

  type HttpContent =
    | NullContent
    | Bytes of byte []
    | SocketTask of (Connection * HttpResult -> Threading.Tasks.Task<unit>)

  and [<Struct>] HttpResult =
    { status        : HttpStatus
      headers       : (string * string) list
      content       : HttpContent
      writePreamble : bool }

  type HttpRuntime =
    { serverKey         : ServerKey
      errorHandler      : ErrorHandler // this shouldn't be here
      mimeTypesMap      : MimeTypesMap
      homeDirectory     : string
      compressionFolder : string
      matchedBinding    : HttpBinding
      cookieSerialiser  : CookieSerialiser
      hideHeader        : bool
      /// Make this true to skip the "Smooth! Suave ... listener started" console
      /// message written when the TCP listener starts. Defaults to false.
      hideStartupMessage : bool
      maxContentLength  : int
      /// Optional sink factory for streaming multipart file parts.
      /// When <c>None</c> (the default), each file part is buffered to a temp file on disk.
      filePartSink      : FilePartSink option
      /// When false, HTTP/2 is disabled: no `h2` in TLS ALPN and no h2c
      /// (upgrade or prior knowledge). Defaults to true.
      http2Enabled      : bool
      /// Largest WebSocket frame payload, in bytes, a client may send.
      webSocketMaxFrameSize : int }
  and [<Struct>] HttpContext =
    { mutable request    : HttpRequest
      runtime    : HttpRuntime
      connection : Connection
      userState  : Dictionary<string, obj>
      response   : HttpResult }

    member x.clientIp trustProxy sources =
      if trustProxy then
        let y = x
        sources
        |> List.fold (fun state source ->
          state |> Choice.bindSnd (fun _ ->
            y.request.header source |> Choice.bindUnit IPAddress.tryParseC))
          (Choice2Of2 ())
        |> Choice.orDefault x.connection.ipAddr
      else
        x.connection.ipAddr

    member x.clientIpTrustProxy =
      x.clientIp true [ "x-real-ip"; "x-forwarded-for" ]

    member x.isLocal =
      IPAddress.IsLoopback (x.clientIp false [])
      
    member x.isLocalTrustProxy =
      IPAddress.IsLoopback (x.clientIp true [ "x-real-ip"; "x-forwarded-for" ])

    member x.clientPort trustProxy sources : Port =
      if trustProxy then
        let y = x
        sources
        |> List.fold (fun state source ->
          state |> Choice.bindSnd (fun _ ->
            y.request.header source
            |> Choice.bind (
              Choice.parser UInt16.TryParse "failed to parse X-Forwarded-Port")))
          (Choice2Of2 "")
        |> Choice.orDefault x.connection.port
      else
        x.connection.port

    member x.clientPortTrustProxy =
      x.clientPort true [ "x-forwarded-port" ]

    member x.clientProto trustProxy sources : string =
      if trustProxy then
        let y = x
        sources
        |> List.fold (fun state source ->
          state |> Choice.bindSnd (fun _ ->
            y.request.header source))
          (Choice2Of2 "")
        |> Choice.orDefault (x.runtime.matchedBinding.scheme.ToString())
      else
        x.runtime.matchedBinding.scheme.ToString()

    member x.clientProtoTrustProxy =
      x.clientProto true [ "x-forwarded-proto" ]

  and ErrorHandler = Exception -> String -> WebPart<HttpContext>

  type WebPart = WebPart<HttpContext>

  /// a module that gives you the `empty` result
  [<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
  module HttpResult =

    /// The empty HttpResult, with a 404 and a HttpContent.NullContent content
    let empty =
      { status        = HTTP_404.status
        headers       = []
        content       = HttpContent.NullContent
        writePreamble = true }

  /// a module that gives you the `empty` (beware) and `create` functions for creating
  /// a HttpRuntime
  [<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
  module HttpRuntime =

    let ServerKeyLength : uint16 = Crypto.KeyLength

    let empty =
      { serverKey         = Crypto.generateKey ServerKeyLength
        errorHandler      = fun _ _ -> fun _ -> async.Return None
        mimeTypesMap      = fun _ -> None
        homeDirectory     = "."
        compressionFolder = "."
        matchedBinding    = HttpBinding.defaults
        cookieSerialiser  = new BinaryFormatterSerialiser()
        hideHeader        = false
        hideStartupMessage = false
        maxContentLength  = 1024
        filePartSink      = None
        http2Enabled      = true
        webSocketMaxFrameSize = 16 * 1024 * 1024 }

    let create serverKey errorHandler mimeTypes homeDirectory compressionFolder
           (*logger*) cookieSerialiser hideHeader hideStartupMessage maxContentLength binding =
      { serverKey         = serverKey
        errorHandler      = errorHandler
        mimeTypesMap      = mimeTypes
        homeDirectory     = homeDirectory
        compressionFolder = compressionFolder
        matchedBinding    = binding
        cookieSerialiser  = cookieSerialiser
        hideHeader        = hideHeader
        hideStartupMessage = hideStartupMessage
        maxContentLength  = maxContentLength
        filePartSink      = None
        http2Enabled      = true
        webSocketMaxFrameSize = 16 * 1024 * 1024 }

  [<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
  module HttpContext =
    let empty =
      { request    = HttpRequest.empty
        userState  = null
        runtime    = HttpRuntime.empty
        connection = Connection.empty
        response   = HttpResult.empty }

    let create request runtime connection writePreamble =
      { request    = request
        userState  = Globals.DictionaryPool.Get()
        runtime    = runtime
        connection = connection
        response   = { status = HTTP_404.status
                       headers = []
                       content = NullContent
                       writePreamble = writePreamble } }

    let request x = x.request
    let userState x = x.userState
    let runtime x = x.runtime
    let response x = x.response

    let addKeepAliveHeader (ctx : HttpContext) =
      match ctx.request.httpVersion, ctx.request.header "connection" with
      | "HTTP/1.0", Choice1Of2 v when String.containsTokenOrdinalCI "keep-alive" v ->
        { ctx with response = { ctx.response with headers = ("Connection","Keep-Alive") :: ctx.response.headers } }
      | _ -> ctx

  let request apply (context : HttpContext) = apply context.request context
  let context apply (context : HttpContext) = apply context context
