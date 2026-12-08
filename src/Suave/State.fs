module Suave.State

open Suave.Cookie
open Suave.Operators

open System.Text.Json

/// A session store is a reader and a writer function pair keyed on strings.
type StateStore =
  /// Get an item from the state store
  abstract get<'T> : string -> 'T option
  /// Set an item in the state store
  abstract set<'T> : string -> 'T -> WebPart
  // Unset an item in the state store
  abstract unset : string -> WebPart

module CookieStateStore =

  /// The user state key for the state store. Always "Suave.State.CookieStateStore".
  [<Literal>]
  let StateStoreType = "Suave.State.CookieStateStore"

  /// The cookie name for the state store. Always "st".
  [<Literal>]
  let StateCookie = "st"

  /// The user state key under which the `secure` flag given to `stateful` is
  /// kept, so that later writes to the state store can re-generate the cookie
  /// with the same flag.
  let internal secureKey = StateStoreType + "-secure"

  /// Was the state cookie of this context created as a Secure cookie?
  let internal isSecure (ctx : HttpContext) =
    match ctx.userState.TryGetValue secureKey with
    | true, (:? bool as secure) -> secure
    | _ -> false

  let write relativeExpiry (cookieName : string) (value : 'T) =
    context (fun ctx ->

      let cookieState =
        { serverKey      = ctx.runtime.serverKey
          cookieName     = StateCookie
          userStateKey   = StateStoreType
          relativeExpiry = relativeExpiry
          secure         = isSecure ctx }

      updateCookies cookieState (function
         | None ->
           Map.empty
           |> Map.add cookieName (box value)
           |> ctx.runtime.cookieSerialiser.serialise

         | Some data ->
           try
             let m = ctx.runtime.cookieSerialiser.deserialise data

             m
             |> Map.add cookieName (box value)
             |> ctx.runtime.cookieSerialiser.serialise
           with ex ->
             Map.empty
             |> Map.add cookieName (box value)
             |> ctx.runtime.cookieSerialiser.serialise))


  let remove relativeExpiry (cookieName : string) =
    context (fun ctx ->

      let cookieState =
        { serverKey      = ctx.runtime.serverKey
          cookieName     = StateCookie
          userStateKey   = StateStoreType
          relativeExpiry = relativeExpiry
          secure         = isSecure ctx }

      updateCookies cookieState (function
        | None ->          
            Map.empty
            |> ctx.runtime.cookieSerialiser.serialise
          
        | Some data ->
            let m =
                try
                    ctx.runtime.cookieSerialiser.deserialise data
                with _ ->
                    Map.empty

            // Although not strictly needed, this allows us to avoid unnecessarily
            // re-serialising the same data if the key is not present.
            if m |> Map.containsKey cookieName then
                try
                    m
                    |> Map.remove cookieName   // Remove the key if we have gotten this far.
                    |> ctx.runtime.cookieSerialiser.serialise
                with _ ->
                    // Return the original data on failure.
                    data
            else
                // Otherwise, just return the original (serialised) data.
                data))

  let stateful relativeExpiry secure : WebPart =
    context (fun ctx ->

      // A state cookie that cannot be read (corrupt, or sealed with another
      // server key) is replaced by an empty state, as when there is none; it
      // used to be answered with 400, echoing the decryption error.
      let cipherTextCorrupt =
        fun _ -> Choice1Of2(Map.empty<string, obj> |> ctx.runtime.cookieSerialiser.serialise)

      // Both values are needed by `write`/`remove` when the state store is
      // updated later in the request, so that the cookie they re-generate
      // keeps the expiry and the Secure flag of the session.
      let setStateContext : WebPart =
        Writers.setUserData (StateStoreType + "-expiry") relativeExpiry
        >=> Writers.setUserData secureKey secure

      cookieState
        { serverKey      = ctx.runtime.serverKey
          cookieName     = StateCookie
          userStateKey   = StateStoreType
          relativeExpiry = relativeExpiry
          secure         = secure }
        (fun () -> Choice1Of2(Map.empty<string, obj> |> ctx.runtime.cookieSerialiser.serialise))
        cipherTextCorrupt
        setStateContext)

  ///
  /// Only save the state for the duration of the browser session.
  let statefulForSession : WebPart =
    stateful Session false

  module HttpContext =

    open System.Collections.Generic

    let private createStateStore (serialiser : CookieSerialiser) (userState : Dictionary<string, obj>) (ss : obj) =
      { new StateStore with
          member x.get key =
            let map =
              try 
                serialiser.deserialise (ss :?> byte [])
              with ex ->
                Map.empty

            map
            |> Map.tryFind key
            |> Option.map (fun z -> JsonSerializer.Deserialize(z :?> JsonElement))
          member x.set key value =
            let expiry = userState.[(StateStoreType + "-expiry")] :?> CookieLife
            write expiry key value
          member x.unset key =
            let expiry = userState.[(StateStoreType + "-expiry")] :?> CookieLife
            remove expiry key
          }

    /// Read the session store from the HttpContext.
    let state (ctx : HttpContext) =
      match ctx.userState.TryGetValue StateStoreType with
      | true, x -> Some (createStateStore ctx.runtime.cookieSerialiser ctx.userState x)
      | _, _ -> None
