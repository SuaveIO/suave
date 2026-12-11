/// Reading request bodies when a web part needs them, with
/// `Globals.readRequestBodiesOnDemand`. With the default (the body is read
/// before the web parts run) `read` does nothing and `tryStream` returns None.
///
/// ```fsharp
/// Globals.readRequestBodiesOnDemand <- true
/// let app =
///   choose [
///     path "/upload" >=> authenticated >=> RequestBody.read handleUpload   // body read after the check
///     path "/php" >=> FastCgi.fastCgi php root ]                           // body streamed through
/// ```
module Suave.RequestBody

open System.IO
open System.Threading.Tasks
open Suave
open Suave.Sockets

/// The body of the current request while it has not been read; implemented
/// by the HTTP/1.x connection and by HTTP/2 streams.
type internal IPendingBody =
  /// True until the body has been read or opened as a stream.
  abstract IsPending : bool
  /// Read the whole body as Suave does by default: the bytes for `rawForm`
  /// (none for `multipart/form-data`, which goes to `files` and
  /// `multiPartFields`).
  abstract ReadAll : unit -> Task<Result<byte[], Error>>
  /// The body's bytes (de-chunked) as a stream, and its length when known.
  abstract OpenStream : unit -> Stream * int64 option
  /// True when, as the body stands now, the connection must close after the
  /// response: what is left of it cannot be skipped.
  abstract ClosesConnection : bool

let internal userStateKey = "Suave.RequestBody.pending"

let internal tryGetPending (ctx : HttpContext) =
  match ctx.userState.TryGetValue userStateKey with
  | true, (:? IPendingBody as body) when body.IsPending -> Some body
  | _ -> None

/// A request body as a stream of its bytes, as the client sent them
/// (de-chunked). `length` is its Content-Length; None for a chunked body.
type RequestBodyStream =
  { stream : Stream
    length : int64 option }

/// True when the request has a body that has not been read yet (only with
/// `Globals.readRequestBodiesOnDemand`).
let isPending (ctx : HttpContext) = (tryGetPending ctx).IsSome

/// Reads a body that has not been read yet, as Suave does by default (into
/// `rawForm`, or for `multipart/form-data` into `files` and `multiPartFields`,
/// within `maxContentLength`), then runs `next`. A malformed or oversized body
/// is answered with 400 or 413 instead, and the connection is closed. With no
/// pending body, runs `next` at once.
let read (next : WebPart) : WebPart =
  fun ctx ->
    match tryGetPending ctx with
    | None -> next ctx
    | Some body ->
      async {
        match! Async.AwaitTask (body.ReadAll()) with
        | Ok raw ->
          return! next { ctx with request = { ctx.request with rawForm = raw } }
        | Result.Error e ->
          let status, message =
            match e with
            | InputDataError (Some 413, msg) -> HTTP_413, msg
            | InputDataError (_, msg) -> HTTP_400, msg
            | ConnectionError msg -> HTTP_400, msg
            | SocketError _ -> HTTP_400, "Bad Request: the request body could not be read"
          // The body was not read to its end: the connection cannot carry
          // another request.
          return Some { ctx with
                          response =
                            { ctx.response with
                                status = status.status
                                headers = [ "Connection", "close" ]
                                content = Bytes (Globals.UTF8.GetBytes message) } }
      }

/// The body of the request as a stream of its raw bytes, when it has not
/// been read yet: a `multipart/form-data` body arrives unparsed, as the client
/// sent it. None when there is no pending body (no body, already read or
/// streamed, or read before the web parts ran because
/// `Globals.readRequestBodiesOnDemand` is off). The stream fails with an
/// `IOException` when the client sends a malformed or oversized body, and
/// must be read before the response is written; what is left unread is
/// skipped or closes the connection, as for a body nobody read.
let tryStream (ctx : HttpContext) : RequestBodyStream option =
  match tryGetPending ctx with
  | None -> None
  | Some body ->
    let stream, length = body.OpenStream()
    Some { stream = stream; length = length }