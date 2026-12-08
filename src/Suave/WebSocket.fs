namespace Suave

module WebSocket =

  open Suave.Sockets
  open Suave.Sockets.Control
  open Suave.Operators
  open Suave.Utils
  open Suave.Utils.AsyncExtensions

  open System
  open System.Security.Cryptography
  open System.Text
  open System.Threading
  open System.Threading.Tasks

  let magicGUID = "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"

  let internal sha1 (x : string) =
    let crpto = SHA1.Create()
    let bytes = Encoding.ASCII.GetBytes x
    let hash = crpto.ComputeHash bytes
    hash

  let handShakeResponse (handShakeToken : string) =
    Writers.setHeader "Upgrade" "websocket"
    >=> Writers.setHeader "Connection" "Upgrade"
    >=> Writers.setHeader "Sec-WebSocket-Accept" handShakeToken
    >=> Response.response HTTP_101 [||] // HTTP 1xx responses  MUST NOT contain a body

  let handShakeWithSubprotocolResponse (subprotocol : string) (handShakeToken : string) =
    Writers.setHeader "Sec-WebSocket-Protocol" subprotocol
    >=> handShakeResponse handShakeToken

  type Opcode = Continuation | Text | Binary | Reserved | Close | Ping | Pong

  let toOpcode = function
    | 0uy -> Continuation
    | 1uy -> Text
    | 2uy -> Binary
    | 3uy | 4uy | 5uy | 6uy | 7uy -> Reserved
    | 8uy -> Close
    | 9uy -> Ping
    | 10uy -> Pong
    | 11uy | 12uy | 13uy | 14uy | 15uy -> Reserved
    | _ -> failwith "Invalid opcode."

  let fromOpcode = function
    | Continuation -> 0uy
    | Text -> 1uy
    | Binary -> 2uy
    | Close -> 8uy
    | Ping -> 9uy
    | Pong -> 10uy
    | _ -> failwith "Invalid opcode usage."

  type CloseCode =
    | CLOSE_NORMAL
    | CLOSE_GOING_AWAY
    | CLOSE_PROTOCO_ERROR
    | CLOSE_UNSUPPORTED
    | CLOSE_NO_STATUS
    | CLOSE_ABNORMAL
    | CLOSE_TOO_LARGE
    | CLOSE_INTERNAL_ERROR
    member x.code =
      match x with
      | CLOSE_NORMAL -> 1000
      | CLOSE_GOING_AWAY -> 1001
      | CLOSE_PROTOCO_ERROR -> 1002
      | CLOSE_UNSUPPORTED -> 1003
      | CLOSE_NO_STATUS -> 1005
      | CLOSE_ABNORMAL -> 1006
      | CLOSE_TOO_LARGE -> 1009
      | CLOSE_INTERNAL_ERROR -> 1011

  type FrameHeader =
    { fin     : bool
      rsv1    : byte
      rsv2    : byte
      rsv3    : byte
      opcode  : Opcode
      hasMask : bool
      length  : int }

  type Frame = {
    OpcodeByte: byte
    EncodedLength: byte[]
    Data: ByteSegment
    }

  type ByteSegmentCapacityException(requiredCapacity: int, actualCapacity: int) =
    inherit Exception(
      "Byte segment provided to read websocket message does not have enough capacity [Required Capacity: " + requiredCapacity.ToString() + ", Actual Capacity: " + actualCapacity.ToString() + "]")

  let internal exctractHeader (arr: byte []) =
    let bytes x = arr.[x]
    let firstByte = bytes 0
    let secondByte = bytes 1
    let length = int <| if secondByte >= 128uy then secondByte - 128uy else secondByte
    let header =
      { fin  = firstByte &&& 128uy <> 0uy
        rsv1 = firstByte &&& 64uy
        rsv2 = firstByte &&& 32uy
        rsv3 = firstByte &&& 16uy
        opcode = firstByte &&& 15uy |> toOpcode
        hasMask = secondByte &&& 128uy <> 0uy
        length = length
      }
    header

  let internal bytesToNetworkOrder (bytes : byte[]) =
    if BitConverter.IsLittleEndian then bytes |> Array.rev else bytes

  /// The payload of a Close frame: the two-byte status code, then the UTF-8 reason.
  let internal closePayload (code : CloseCode) (reason : string) : ByteSegment =
    Memory
      [| yield! BitConverter.GetBytes (uint16 code.code) |> bytesToNetworkOrder
         yield! Encoding.UTF8.GetBytes reason |]

  let writeFrame (connection: Connection) (f: Frame) : SocketOp<unit> = 
    socket {
      let! _ = connection.transport.write (new Memory<byte>([| f.OpcodeByte |]))
      let! _ = connection.transport.write (new Memory<byte>(f.EncodedLength))
      let! _ = connection.transport.write f.Data
      return ()
    }

  let internal frame (opcode : Opcode) (data : ByteSegment)  (fin : bool) =

    let firstByte = fromOpcode opcode

    let firstByte = if fin then firstByte ||| 128uy else firstByte

    let encodedLength =
        match data.Length with
        | l when l >= 65536 ->
          [| yield 127uy
             yield! BitConverter.GetBytes(uint64 data.Length) |> bytesToNetworkOrder |]
        | l when l >= 126 ->
          [| yield 126uy
             yield! BitConverter.GetBytes(uint16 data.Length) |> bytesToNetworkOrder |]
        | _ -> [| byte (data.Length) |]

    { Frame.OpcodeByte = firstByte; EncodedLength = encodedLength; Data = data }

  let readBytes (connection : Connection) (n : int) : SocketOp<byte[]> =
    ValueTask<Result<byte[],Error>>(
      task {
        let arr = Array.zeroCreate n
        let mutable offset = 0
        let reader = connection.reader
        do! reader.readPostData n (fun a count ->
            let source = a.Span.Slice(0,count)
            let target = new Span<byte>(arr,offset,count)
            source.CopyTo(target)
            offset <- offset + count)
        if offset = n then
          return Ok arr
        else
          // readPostData aborts silently on EOF / cancellation; surface it as
          // a connection error so the WebSocket reader does not interpret the
          // zero-filled buffer as a valid frame and spin on it forever.
          return Result.Error (ConnectionError (sprintf "short read: expected %d bytes, got %d" n offset))
      })

  let readBytesIntoByteSegment retrieveByteSegment (connection : Connection) (n : int) : SocketOp<ByteSegment> =
    let byteSegmentRetrieved: ByteSegment = retrieveByteSegment n

    let byteSegment =
        match byteSegmentRetrieved.Length with
        | count when count = n -> byteSegmentRetrieved
        | count when count < n -> raise (ByteSegmentCapacityException(n, byteSegmentRetrieved.Length))
        | _ -> byteSegmentRetrieved.Slice(0,n)

    let mutable offset = 0
    let reader = connection.reader
    ValueTask<Result<ByteSegment,Error>>(
      task{
        do! reader.readPostData n (fun a count ->
          let source = a.Span.Slice(0,count)
          let target = byteSegment.Span.Slice(offset,count)
          source.CopyTo(target)
          offset <- offset + count)
        if offset = n then
          return Ok byteSegment
        else
          return Result.Error (ConnectionError (sprintf "short read: expected %d bytes, got %d" n offset))
      })

  type internal Cont<'t> = 't -> unit

  let fork f = ThreadPool.QueueUserWorkItem(WaitCallback(f)) |> ignore

  /// The largest frame payload, in bytes, a `WebSocket` accepts when none is
  /// given; see `SuaveConfig.webSocketMaxFrameSize`.
  let defaultMaxFrameSize = 16 * 1024 * 1024

  /// This class represents a WebSocket connection, it provides an interface to read and write to a WebSocket.
  type WebSocket(connection : Connection, subprotocol: string option, maxFrameSize : int) =

    let mutable frameLimit = maxFrameSize

    let readExtendedLength header = socket {
      if header.length = 126 then
          let! bytes = readBytes connection 2
          return uint64(bytes.[0]) * 256UL + uint64(bytes.[1])
        elif header.length = 127 then
          let! bytes = readBytes connection 8
          return uint64(bytes.[0]) * 65536UL * 65536UL * 65536UL * 256UL +
          uint64(bytes.[1]) * 65536UL * 65536UL * 65536UL +
          uint64(bytes.[2]) * 65536UL * 65536UL * 256UL +
          uint64(bytes.[3]) * 65536UL * 65536UL +
          uint64(bytes.[4]) * 65536UL * 256UL +
          uint64(bytes.[5]) * 65536UL +
          uint64(bytes.[6]) * 256UL +
          uint64(bytes.[7])
        else
          return uint64(header.length)
      }

    let writeSemaphore = new SemaphoreSlim(1, 1)
    let readSemaphore  = new SemaphoreSlim(1, 1)

    let runAsyncWithSemaphore (semaphore: SemaphoreSlim) asyncAction = task {
      do! semaphore.WaitAsync()
      try
        return! asyncAction
      finally
        semaphore.Release() |> ignore
      }

    let sendFrame opcode bs fin =
      let frame = frame opcode bs fin
      SocketOp.ofTask (runAsyncWithSemaphore writeSemaphore ((writeFrame connection frame).AsTask()))

    let readFrameIntoSegment (byteSegmentForLengthFunc: int -> ByteSegment) = socket {
      //assert (Seq.length connection.segments = 0)
      let! arr = readBytes connection 2
      let header = exctractHeader arr
      let! extendedLength = readExtendedLength header

      // RFC 6455 §5.1-5.5: a client frame MUST be masked, no extension is
      // negotiated so the RSV bits MUST be clear, reserved opcodes MUST NOT be
      // used, and a control frame MUST be final with at most 125 bytes. On any
      // of these the connection is failed with 1002 before the payload is read.
      let isControl = header.opcode = Close || header.opcode = Ping || header.opcode = Pong
      let violation =
        if not header.hasMask then Some "Client frames must be masked"
        elif header.rsv1 ||| header.rsv2 ||| header.rsv3 <> 0uy then Some "Reserved bits must be clear"
        elif header.opcode = Reserved then Some "Reserved opcode"
        elif isControl && (not header.fin || extendedLength > 125UL) then Some "Invalid control frame"
        else None
      match violation with
      | Some reason ->
        do! sendFrame Close (closePayload CLOSE_PROTOCO_ERROR reason) true
        return! SocketOp.abort (InputDataError(None, reason))
      | None ->

      let! mask = readBytes connection 4

      // Refuse oversized frames before asking for (or allocating) a buffer.
      if extendedLength > uint64 (max 0 frameLimit) then
        let reason = sprintf "Frame size of %d bytes exceeds maximum of %d bytes" extendedLength frameLimit
        do! sendFrame Close (closePayload CLOSE_TOO_LARGE reason) true
        return! SocketOp.abort (InputDataError(None, reason))
      else
        let! frame = readBytesIntoByteSegment byteSegmentForLengthFunc connection (int extendedLength)

        for i = 0 to (int extendedLength) - 1 do
          frame.Span.[i] <- frame.Span.[i] ^^^ mask.[i % 4]

        return header.opcode, frame, header.fin
      }

    member this.read () = socket {
      return! SocketOp.ofTask (runAsyncWithSemaphore readSemaphore ((readFrameIntoSegment (Array.zeroCreate >> Memory)).AsTask()))
      }

    /// Reads from the websocket and puts the data into a ByteSegment selected by the byteSegmentForLengthFunc parameter
    /// <param name="byteSegmentForLengthFunc">A function that takes in the message length in bytes required to hold the next websocket message and returns an appropriately sized ArraySegment of bytes</param>
    member this.readIntoByteSegment byteSegmentForLengthFunc = 
      SocketOp.ofTask (runAsyncWithSemaphore readSemaphore ((readFrameIntoSegment byteSegmentForLengthFunc).AsTask()))

    member this.send opcode bs fin = sendFrame opcode bs fin

    member this.subprotocol = subprotocol

    /// The largest frame payload, in bytes, this socket accepts; frames that
    /// announce more are answered with close code 1009 and end the connection.
    /// Initialised from `SuaveConfig.webSocketMaxFrameSize`.
    member this.maxFrameSize
      with get () = frameLimit
      and set v = frameLimit <- v

    new (connection : Connection, subprotocol : string option) =
      WebSocket(connection, subprotocol, defaultMaxFrameSize)

  /// Runs the handler of an upgraded connection. Nothing may be written as an
  /// HTTP response after the 101, so an exception is reported, answered with
  /// close code 1011 and turned into an error result.
  let internal runUpgraded (webSocket : WebSocket) (continuation : WebSocket -> HttpContext -> SocketOp<unit>) (ctx : HttpContext) : SocketOp<unit> =
    ValueTask<Result<unit,Error>>(
      task {
        try
          return! (continuation webSocket ctx).AsTask()
        with ex ->
          Globals.writeMessage $"WebSocket handler failed: {ex}"
          try
            let! _ = webSocket.send Close (closePayload CLOSE_INTERNAL_ERROR "Internal server error") true
            ()
          with _ ->
            ()
          return Result.Error (ConnectionError ex.Message)
      })

  /// The 101 response for a handshake with `webSocketKey`.
  let internal upgradeResponse webSocketProtocol (webSocketKey : string) =
    let webSocketHash = sha1 <| webSocketKey + magicGUID
    let handShakeToken = Convert.ToBase64String webSocketHash
    match webSocketProtocol with
    | Some subprotocol -> handShakeWithSubprotocolResponse subprotocol handShakeToken
    | None -> handShakeResponse handShakeToken

  /// The context returned after an upgrade: it carries the 101 response that
  /// was sent, so a logging WebPart sees it, but writes nothing more.
  let internal upgradedContext webSocketProtocol webSocketKey (ctx : HttpContext) = async {
    let! sent = upgradeResponse webSocketProtocol webSocketKey ctx
    return! Control.CLOSE (defaultArg sent ctx)
  }

  let internal handShakeAux webSocketProtocol webSocketKey continuation (ctx : HttpContext) =
    socket {
      let! a = SocketOp.ofTask ((new HttpOutput(ctx.connection,ctx.runtime)).run ctx.request (upgradeResponse webSocketProtocol webSocketKey))
      
      // Mark connection as long-lived (WebSocket) to prevent health checker from closing it
      ctx.connection.isLongLived <- true
      
      let webSocket = new WebSocket(ctx.connection, webSocketProtocol, ctx.runtime.webSocketMaxFrameSize)
      do! runUpgraded webSocket continuation ctx
    }

  let chooseSubprotocol (subprotocol : string) (requestSubprotocols : string []) (ctx : HttpContext) = async {
    if Array.exists ((=) subprotocol) requestSubprotocols then
      return Some subprotocol
    else
      return None
  }

  let validateConnectionHeader (header:Choice<string,string>) =
    match header with
    | Choice1Of2 s ->
      let parts =
        s.ToLower().Split([|','|],StringSplitOptions.RemoveEmptyEntries)
        |> Array.map (fun (s:string) -> s.Trim())
      Array.contains "upgrade" parts
    | _ ->
      false

  let validateHandShake (ctx : HttpContext) =
    let r = ctx.request
    if r.``method`` <> HttpMethod.GET then
      Choice2Of2 (RequestErrors.METHOD_NOT_ALLOWED "Method not allowed" ctx)
    elif r.header "upgrade" |> Choice.map (fun s -> s.ToLower()) <> Choice1Of2 "websocket" then
      Choice2Of2 (RequestErrors.BAD_REQUEST "Bad Request" ctx)
    else
      if validateConnectionHeader (r.header "connection") then
        match r.header "sec-websocket-key" with
        | Choice1Of2 webSocketKey -> Choice1Of2 webSocketKey
        | _ -> Choice2Of2 (RequestErrors.BAD_REQUEST "Missing 'sec-websocket-key' header" ctx)
      else
        Choice2Of2 (RequestErrors.BAD_REQUEST "Bad Request" ctx)

  /// The handShakeWithSubprotocol combinator captures a WebSocket and pass it to the provided `continuation`
  let handShakeWithSubprotocol (choose : string [] -> HttpContext -> Async<string option>) (continuation : WebSocket -> HttpContext -> SocketOp<unit>) (ctx : HttpContext) =
    async {
      match validateHandShake ctx with
      | Choice1Of2 webSocketKey ->
        let! subprotocol =
          match ctx.request.header "sec-websocket-protocol" with
          | Choice1Of2 webSocketProtocol ->
            choose (webSocketProtocol.Split(',', StringSplitOptions.TrimEntries ||| StringSplitOptions.RemoveEmptyEntries)) ctx
          | _ -> async.Return None

        let! a = (handShakeAux subprotocol webSocketKey continuation ctx).AsTask()
        match a with
        | Ok _ ->
          do ()
        | Result.Error err ->
          do ()
        return! upgradedContext subprotocol webSocketKey ctx
      | Choice2Of2 response -> return! response
    }

  /// The handShake combinator captures a WebSocket and pass it to the provided `continuation`
  let handShakeTask (continuation : WebSocket -> HttpContext -> SocketOp<unit>) (ctx : HttpContext) = task {
    match validateHandShake ctx with
    | Choice1Of2 webSocketKey ->
      let! a = (handShakeAux None webSocketKey continuation ctx).AsTask()
      match a with
      | Ok _ ->
        do ()
      | Result.Error err ->
        Globals.writeMessage $"WebSocket disconnected {err}"
      return! upgradedContext None webSocketKey ctx
    | Choice2Of2 response ->
      return! response
  }

  let handShake (continuation : WebSocket -> HttpContext -> SocketOp<unit>) (ctx : HttpContext) =
    // Return handShakeTask's context: after an upgrade it carries the 101 that
    // was sent but writes nothing more, and a refused handshake carries its
    // 400/405 response.
    handShakeTask continuation ctx |> Async.AwaitTask
