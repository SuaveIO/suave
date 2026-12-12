namespace Suave

module Cookie =

  open System
  open System.Globalization
  open Suave.Operators
  open Suave.Utils

  type CookieLife =
    | Session
    | MaxAge of duration:TimeSpan

  type CookieError =
    | NoCookieFound of cookieName:string
    | DecryptionError of error:Crypto.SecretboxDecryptionError

  let parseCookies (cookieString : string) : HttpCookie list =
    cookieString.Split([|';'|], StringSplitOptions.RemoveEmptyEntries)
    |> Array.toList
    |> List.map (String.trim)
    |> List.map (fun (cookie : string) ->
        match cookie.IndexOf("=") with
        | idx when idx + 1 = cookie.Length ->
          // no value is set
          None

        | idx when idx > 0 ->
          let name = String.trim (cookie.Substring(0, idx))
          let value = String.trim (cookie.Substring(idx + 1))
          Some (HttpCookie.createKV name value)

        | _ ->
          None)
    |> List.choose id

  let parseResultCookie (cookieString : string) : HttpCookie =
    let parseExpires (str : string) =
      DateTimeOffset.ParseExact(str, "R", CultureInfo.InvariantCulture)
    let parseSameSite (str : string) =
      match str with
      | "Strict" -> Some Strict
      | "Lax" -> Some Lax
      | _ -> None
    cookieString.Split(';')
    |> Array.map (fun (x : string) ->
        // Only the first '=' separates name and value: base64 values end in '='.
        let parts = x.Split('=', 2)
        if parts.Length > 1 then
          parts.[0].Trim(), parts.[1].Trim()
        else
          parts.[0].Trim(), "")
    |> Array.fold (fun (iter, (cookie : HttpCookie)) -> function
        | name, value when iter = 0 -> iter + 1, { cookie with name = name
                                                               value = value }
        | "Domain", domain          -> iter + 1, { cookie with domain = Some domain }
        | "Path", path              -> iter + 1, { cookie with path = Some path }
        | "Expires", expires        -> iter + 1, { cookie with expires = Some (parseExpires expires) }
        | "HttpOnly", _             -> iter + 1, { cookie with httpOnly = true }
        | "Secure", _               -> iter + 1, { cookie with secure = true }
        | "SameSite", sameSite      -> iter + 1, { cookie with sameSite = parseSameSite sameSite}
        | _                         -> iter + 1, cookie)
        (0, { HttpCookie.empty with httpOnly = false }) // default when parsing
    |> snd

  type HttpRequest with

    /// Get yourself a dictionary of cookie-name to Cookie.
    member x.cookies =
      x.headers
      |> Seq.toList
      |> List.filter (fun (name, _) -> name.Equals "cookie")
      |> List.collect (snd >> parseCookies)
      |> List.fold (fun cookies cookie ->
          cookies |> Map.add cookie.name cookie)
          Map.empty

  type HttpResult with

    member x.cookies =
      x.headers
      |> List.filter (fst >> (String.equalsOrdinalCI Headers.Fields.Response.setCookie))
      |> List.map (snd >> String.trim)
      |> List.map parseResultCookie
      |> List.fold (fun cookies cookie ->
          cookies |> Map.add cookie.name cookie)
          Map.empty

  let private clientCookieFrom (httpCookie : HttpCookie) =
    let ccn = String.Concat [ httpCookie.name; "-client" ]
    { HttpCookie.createKV ccn httpCookie.name
        with httpOnly = false
             secure    = httpCookie.secure
             expires   = httpCookie.expires }

  /// Set +relativeExpiry time span on the expiry time of the http cookie
  /// and generate a corresponding client-side cookie with the same expiry, that
  /// has as its data, the cookie name of the http cookie.
  let private slidingExpiry (relativeExpiry : CookieLife) (httpCookie : HttpCookie) =
    let cookieName = httpCookie.name
    let expiry =
      match relativeExpiry with
      | Session -> None
      | MaxAge ts  -> Some (Globals.utcNow().Add ts)
    let httpCookie = { httpCookie with expires = expiry }
    httpCookie, clientCookieFrom httpCookie

  let setCookie (cookie : HttpCookie) (ctx : HttpContext) =
    let notSetCookie : string * string -> bool =
      fst >> (String.equalsOrdinalCI Headers.Fields.Response.setCookie >> not)

    let cookieHeaders =
      ctx.response.cookies
      |> Map.add cookie.name cookie // possibly overwrite
      |> Map.toList
      |> List.map snd // get HttpCookie-s
      |> List.map HttpCookie.toHeader

    let headers' =
      cookieHeaders
      |> List.fold (fun headers header ->
          (Headers.Fields.Response.setCookie, header) :: headers)
          (ctx.response.headers |> List.filter notSetCookie)

    succeed { ctx with response = { ctx.response with headers = headers' } }


  let unsetCookie (name : string) =
    let startEpoch = DateTimeOffset(1970, 1, 1, 0, 0, 1, TimeSpan.Zero) |> Some
    let stringValue = HttpCookie.toHeader { HttpCookie.createKV name "x" with expires = startEpoch }
    Writers.addHeader Headers.Fields.Response.setCookie stringValue

  let setPair (httpCookie : HttpCookie) (clientCookie : HttpCookie) : WebPart =
    setCookie httpCookie
    >=> setCookie clientCookie

  let unsetPair httpCookieName : WebPart =
    unsetCookie httpCookieName >=> unsetCookie (String.Concat [ httpCookieName; "-client" ])

  type CookiesState =
    { serverKey      : ServerKey
      cookieName     : string
      userStateKey   : string
      relativeExpiry : CookieLife
      secure         : bool }

  [<CompilationRepresentation(CompilationRepresentationFlags.ModuleSuffix)>]
  module CookiesState =

    let create serverKey cookieName userStateKey relativeExpiry secure =
      { serverKey      = serverKey
        cookieName     = cookieName
        userStateKey   = userStateKey
        relativeExpiry = relativeExpiry
        secure         = secure }

  /// How long the sealed value of a cookie with `CookieLife.Session` stays
  /// valid after it was last written. Browser-session cookies have no expiry
  /// of their own, so without this a copied value would work for ever. Every
  /// request through `cookieState` (and so `authenticate` and `stateful`)
  /// writes the cookie again, so this is an idle timeout. Defaults to 1 day.
  let mutable sessionLifetime = TimeSpan.FromDays 1.

  /// The longest a sealed cookie stays valid after it was first issued, at
  /// login for `authenticate`, however active the session: every request
  /// through `cookieState` (and so `authenticate` and `stateful`) seals it
  /// again with a later expiry, so without this a copied value that keeps
  /// being used would work for ever. None (the default) sets no limit. A
  /// cookie issued while this was None counts from when it is next used.
  let mutable absoluteLifetime : TimeSpan option = None

  /// When a value issued at `issued` and sealed now for `relativeExpiry`
  /// stops opening.
  let private sealedExpiry (relativeExpiry : CookieLife) (issued : DateTimeOffset) =
    let sliding =
      match relativeExpiry with
      | Session -> Globals.utcNow().Add sessionLifetime
      | MaxAge ts -> Globals.utcNow().Add ts
    match absoluteLifetime with
    | Some lifetime when issued.Add lifetime < sliding -> issued.Add lifetime
    | _ -> sliding

  /// `generateCookies` for a value first issued at `issued`.
  let private generateCookiesIssued serverKey cookieName relativeExpiry secure (issued : DateTimeOffset) plainData =
    let enc, _ = Bytes.cookieEncoding
    let expires = Some (sealedExpiry relativeExpiry issued)
    // The time of issue is only sealed when it is needed, so that otherwise
    // the cookie stays in the format earlier versions read.
    let sealedData =
      match absoluteLifetime with
      | Some _ -> Crypto.sealIssued serverKey cookieName expires issued plainData
      | None -> Crypto.seal serverKey cookieName expires plainData

    match sealedData with
    | Choice1Of2 cookieData ->
      let encodedData = enc cookieData
      { HttpCookie.createKV cookieName encodedData
          with httpOnly = true
               secure   = secure }
      |> slidingExpiry relativeExpiry

    | Choice2Of2 err ->
      failwith $"Suave internal error on encryption {err}"

  /// The cookie's value is sealed (`Crypto.seal`) for the cookie's name with
  /// keys derived from `serverKey`, and expires with the cookie: a value
  /// copied from another cookie, or kept after it expired, does not open.
  /// With `absoluteLifetime`, it also expires that long after now.
  let generateCookies serverKey cookieName relativeExpiry secure plainData =
    generateCookiesIssued serverKey cookieName relativeExpiry secure (Globals.utcNow()) plainData

  /// `readCookies`, with when the value was first issued, if it was sealed
  /// with that. A value past `absoluteLifetime` is expired.
  let private readCookiesIssued key cookieName (cookies : Map<string, HttpCookie>) =
    let _, dec = Bytes.cookieEncoding
    match Map.tryFind cookieName cookies with
    | None -> Choice2Of2 (NoCookieFound cookieName)
    | Some cookie ->
      // A value that is not valid cookie encoding is a corrupt cookie, like
      // one that fails to decrypt: it used to throw, answering 500 to every
      // request that carried it.
      match (try Some (dec cookie.value) with _ -> None) with
      | None ->
        Choice2Of2 (DecryptionError (Crypto.AlteredOrCorruptMessage "the cookie value is not valid cookie encoding"))
      | Some cipherData ->
        let now = Globals.utcNow()
        match Crypto.unsealIssued key cookieName now cipherData with
        | Choice2Of2 err -> Choice2Of2 (DecryptionError err)
        | Choice1Of2 (plainText, issued) ->
          match absoluteLifetime, issued with
          | Some lifetime, Some issued when now >= issued.Add lifetime ->
            Choice2Of2 (DecryptionError (Crypto.ExpiredMessage ("the session began at " + issued.ToString("R") + " and has passed Cookie.absoluteLifetime")))
          | _ ->
            Choice1Of2 (cookie, plainText, issued)

  /// Tries to read the cookie by `cookieName` from the mapping of cookie-name
  /// to cookie. If it exists, it is decrypted with the `cryptoKey`.
  let readCookies key cookieName (cookies : Map<string, HttpCookie>) =
    readCookiesIssued key cookieName cookies
    |> Choice.map (fun (cookie, plainText, _) -> cookie, plainText)

  let refreshCookies expiry cookie : WebPart =
    slidingExpiry expiry cookie ||> setPair

  let updateCookies (csctx : CookiesState) fPlainText : WebPart =
    context (fun ctx ->
      let plainText, issued =
        match readCookiesIssued csctx.serverKey csctx.cookieName ctx.response.cookies with
        | Choice1Of2 (_, plainText, issued) ->
          //debug "Existing cookie"
          fPlainText (Some plainText), issued

        | Choice2Of2 _ ->
          //debug "First time"
          fPlainText None, None

      // Since the contents will completely change every write, we simply re-generate the cookie
      generateCookiesIssued csctx.serverKey csctx.cookieName
                            csctx.relativeExpiry csctx.secure
                            (issued |> Option.defaultWith Globals.utcNow)
                            plainText
      ||> setPair
      >=> Writers.setUserData csctx.userStateKey plainText)

  let cookieState (csctx : CookiesState)
                   // unit -> plain text to store OR something to run of your own!
                   (noCookie : unit -> Choice<byte [], WebPart>)
                   (decryptionFailure   : _ -> Choice<byte [], WebPart>)
                   (fSuccess : WebPart)
                   : WebPart =
    context (fun ctx ->
      let setCookiesIssued issued plainText =
        let httpCookie, clientCookie =
          generateCookiesIssued csctx.serverKey csctx.cookieName
                                csctx.relativeExpiry csctx.secure
                                issued plainText

        setPair httpCookie clientCookie
          >=> Writers.setUserData csctx.userStateKey plainText
      let setCookies plainText = setCookiesIssued (Globals.utcNow()) plainText

      match readCookiesIssued csctx.serverKey csctx.cookieName ctx.request.cookies with
      | Choice1Of2 (_, plainText, issued) ->
        // Sealed again rather than only re-sent, so the expiry inside the
        // value slides with the cookie's (and the Secure flag comes from the
        // state: clients never send it back). The time of issue is kept, so
        // `absoluteLifetime` counts from the start of the session.
        setCookiesIssued (issued |> Option.defaultWith Globals.utcNow) plainText >=> fSuccess

      | Choice2Of2 (NoCookieFound _) ->
        match noCookie () with
        | Choice1Of2 plainText ->
          setCookies plainText >=> fSuccess

        | Choice2Of2 wp_kont ->
          wp_kont

      | Choice2Of2 (DecryptionError err) ->
        match decryptionFailure err with
        | Choice1Of2 plainText ->
          setCookies plainText >=> fSuccess
        | Choice2Of2 wpKont    ->
          wpKont >=> unsetPair csctx.cookieName)
