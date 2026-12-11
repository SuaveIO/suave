namespace Suave

module Http2 =

  let connectionPreface = "PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"

  type ErrorCode =
    | NoError
    | ProtocolError
    | InternalError
    | FlowControlError
    | SettingsTimeout
    | StreamClosed
    | FrameSizeError
    | RefusedStream
    | Cancel
    | CompressionError
    | ConnectError
    | EnhanceYourCalm
    | InadequateSecurity
    | HTTP11Required
    | UnknownErrorCode of int

  let fromErrorCode = function
    | NoError              -> 0x0
    | ProtocolError        -> 0x1
    | InternalError        -> 0x2
    | FlowControlError     -> 0x3
    | SettingsTimeout      -> 0x4
    | StreamClosed         -> 0x5
    | FrameSizeError       -> 0x6
    | RefusedStream        -> 0x7
    | Cancel               -> 0x8
    | CompressionError     -> 0x9
    | ConnectError         -> 0xa
    | EnhanceYourCalm      -> 0xb
    | InadequateSecurity   -> 0xc
    | HTTP11Required       -> 0xd
    | UnknownErrorCode w  -> w

  let toErrorCode = function
    | 0x0 -> NoError
    | 0x1 -> ProtocolError
    | 0x2 -> InternalError
    | 0x3 -> FlowControlError
    | 0x4 -> SettingsTimeout
    | 0x5 -> StreamClosed
    | 0x6 -> FrameSizeError
    | 0x7 -> RefusedStream
    | 0x8 -> Cancel
    | 0x9 -> CompressionError
    | 0xa -> ConnectError
    | 0xb -> EnhanceYourCalm
    | 0xc -> InadequateSecurity
    | 0xd -> HTTP11Required
    | w   -> UnknownErrorCode w

  open Utils.BitOperations

  let testEndStream x = isset x 0
  let testAck x = isset x 0
  let testEndHeader x = isset x 2
  let testPadded x = isset x 3
  let testPriority x = isset x 5

  let setEndStream x = set x 0
  let setAck x = set x 0
  let setEndHeader x = set x 2
  let setPadded x = set x 3
  let setPriority x = set x 5

  type FrameHeader = {
    // the length field allows payloads of up to 2^24 bytes (~16MB) per frame
    length : int32;
    ``type`` : byte;
    flags : byte;
    streamIdentifier : int32 }

  type Settings =
    { headerTableSize : int32
    ; enablePush : bool
    ; maxConcurrentStreams : int32 option
    ; initialWindowSize : int32
    ; maxFrameSize : int32
    ; maxHeaderBlockSize : int32 option
    }

  let defaultSetting =
    { headerTableSize = 4096
    ; enablePush = true
    ; maxConcurrentStreams = None
    ; initialWindowSize = 65535
    ; maxFrameSize = 16384
    ; maxHeaderBlockSize = None
    }

  let setHeaderTableSize settings s =
    { settings with headerTableSize = s }

  let setEnablePush settings s =
    { settings with enablePush = s }

  let setMaxConcurrentStreams settings s =
    { settings with maxConcurrentStreams = s }

  let setInitialWindowSize settings s =
    { settings with initialWindowSize = s }

  let setMaxFrameSize settings s =
    { settings with maxFrameSize = s }

  let setMaxHeaderBlockSize settings s =
    { settings with maxHeaderBlockSize = s }

  open System
  open System.Threading.Tasks
  open Suave.Sockets
  open Suave.Sockets.Control
  open Suave.Sockets.Control.SocketMonad

  /// Read exactly `n` bytes from the connection's pipe reader into a fresh array.
  /// Replaces the legacy `ConnectionFacade.readBytesToArray` helper that no longer
  /// exists on the current facade. Used by the HTTP/2 frame reader.
  ///
  /// Returns an `Error` if fewer than `n` bytes are available before the pipe
  /// stops yielding data (e.g. peer closed the connection mid-frame), since
  /// short reads on HTTP/2 frames are protocol errors per RFC 7540 §5.4.1.
  let readBytes (facade: ConnectionFacade) (n: int) : SocketOp<byte[]> =
    ValueTask<Result<byte[], Error>>(
      task {
        let buf = Array.zeroCreate n
        let mutable offset = 0
        do! facade.Connection.reader.readPostData n (fun mem count ->
              let source = mem.Span.Slice(0, count)
              let target = Span<byte>(buf, offset, count)
              source.CopyTo target
              offset <- offset + count)
        if offset = n then
          return Ok buf
        else
          return Result.Error (ConnectionError (sprintf "short read: expected %d bytes, got %d" n offset))
      })

  let checkEndianness (b : byte []) =
    if (BitConverter.IsLittleEndian) then
      Array.Reverse b
    b

  /// Get 31-bit int from 4-byte array (which MUST be in network order)
  let get31Bit (data: byte []) =
    data.[0] <- data.[0] &&& 127uy
    BitConverter.ToInt32(checkEndianness data, 0)

  let get24BitBytes (value : Int32) =
    let bytes = BitConverter.GetBytes value
    if BitConverter.IsLittleEndian then
      [| bytes.[2]; bytes.[1]; bytes.[0] |]
    else
      [| bytes.[0]; bytes.[1]; bytes.[2] |]

  let parseFrameHeader (bytes : byte[]) =
    assert(bytes.Length = 9)

    let frameLength = ((int bytes.[0]) <<< 16) ||| ((int bytes.[1]) <<< 8) ||| (int bytes.[2])

    let frameType  = bytes.[3]; // 4th byte in frame header is TYPE
    let frameFlags = bytes.[4]; // 5th byte is FLAGS

    let frameStreamIdData = Array.zeroCreate<byte> 4
    Array.Copy (bytes, 5, frameStreamIdData, 0, 4)

    // turn off most significant bit
    let streamIdentifier = get31Bit frameStreamIdData

    { length = frameLength;
      ``type`` = frameType;
      flags = frameFlags;
      streamIdentifier = streamIdentifier }

  let encodeFrameHeader (header : FrameHeader) =

    let bytes = Array.zeroCreate<byte> 9

    let encodedLength = get24BitBytes header.length
    bytes.[0] <- encodedLength.[0]
    bytes.[1] <- encodedLength.[1]
    bytes.[2] <- encodedLength.[2]

    bytes.[3] <- header.``type``
    bytes.[4] <- header.flags

    let encodedStreamIdentifier = BitConverter.GetBytes header.streamIdentifier |> checkEndianness

    encodedStreamIdentifier.[0] <- encodedStreamIdentifier.[0] &&& 127uy

    bytes.[5] <- encodedStreamIdentifier.[0]
    bytes.[6] <- encodedStreamIdentifier.[1]
    bytes.[7] <- encodedStreamIdentifier.[2]
    bytes.[8] <- encodedStreamIdentifier.[3]

    bytes

  let readFrameHeader (facade:ConnectionFacade) = socket{
    let! bytes = readBytes facade 9
    return parseFrameHeader bytes
    }

  type Priority =
    { exclusive : bool
    ; streamIdentifier : int32
    ; weight: byte
  }

  type FramePayload =
    | Data of byte [] * bool
    | Headers of (Priority option * byte[])
    | Priority of Priority option
    | RstStream of ErrorCode
    | Settings of bool * Settings
    | PushPromise of int32 * byte []
    | Ping of bool * byte []
    | GoAway of int32 * ErrorCode * byte[]
    | WindowUpdate of int32
    | Continuation of byte[]
//    | Unknown of byte * byte[]

  type PayloadDecoder = FrameHeader -> byte [] -> FramePayload

  type Frame = FrameHeader * FramePayload

  let isPriority bs = bs &&& 0x20uy = 0x20uy

  let removePadding (header: FrameHeader) (payload: byte[]) =
    let isPadded = (header.flags &&& 0x8uy) = 0x8uy
    let i, padding = if isPadded then 1, payload.[0] else 0,0uy

    let data = Array.zeroCreate(payload.Length - (i + (int padding)))
    Array.Copy (payload, i, data, 0, data.Length);
    data

  let parseData (header: FrameHeader) (payload: byte[]) =
    assert(header.``type`` = 0uy)
    //  If a DATA frame is received whose stream identifier field is 0x0,
    // the recipient MUST respond with a connection error (Section 5.4.1) of type PROTOCOL_ERROR.
    let isEndStream = (header.flags &&& 0x1uy) = 0x1uy
    let data = removePadding header payload
    Data (data, isEndStream)

  let priority (header: FrameHeader) (payload: byte []) =
    let priority = isPriority header.flags

    if priority then
      let dependecyData = Array.zeroCreate 4
      Array.Copy(payload, 0, dependecyData, 0, 4)
      let exclusive = (payload.[0] &&& 0x80uy) <> 0uy
      let dependency = get31Bit dependecyData
      // RFC 7540 §6.3: wire weight is one less than the logical weight.
      let weight = payload.[4] + 1uy

      Some ({ exclusive = exclusive; streamIdentifier = dependency;weight = weight})
    else
      None

  let parseHeaders (header: FrameHeader) (payload: byte[]) =
    assert(header.``type`` = 1uy)
    let data = removePadding header payload

    match priority header data with
    | Some p ->
      // Skip the 5-byte stream-dependency + weight prefix; the remainder is the
      // header block fragment.
      let headerBlockFragment = Array.zeroCreate (data.Length - 5)
      Array.Copy(data, 5, headerBlockFragment, 0, data.Length - 5)
      Headers (Some p, headerBlockFragment)
    | None ->
      Headers (None, data)

  let parsePriority (header: FrameHeader) (payload: byte[]) =
    assert(header.``type`` = 2uy)
    // A PRIORITY frame always carries a 5-byte payload (stream dependency + weight);
    // it does not gate on the PRIORITY flag the way HEADERS does.
    if payload.Length >= 5 then
      let dependencyData = Array.zeroCreate 4
      Array.Copy(payload, 0, dependencyData, 0, 4)
      let exclusive = (payload.[0] &&& 0x80uy) <> 0uy
      let dependency = get31Bit dependencyData
      // RFC 7540 §6.3: wire weight is one less than the logical weight.
      let weight = payload.[4] + 1uy
      Priority (Some { exclusive = exclusive; streamIdentifier = dependency; weight = weight })
    else
      Priority None

  let parseRstStream (header: FrameHeader) (payload: byte[]) =
    assert(header.``type`` = 3uy)
    // RFC 7540 §6.4: payload is a 32-bit error code (big-endian).
    let codeData = Array.zeroCreate<byte> 4
    Array.Copy(payload, 0, codeData, 0, 4)
    let code = BitConverter.ToUInt32(checkEndianness codeData, 0)
    RstStream (toErrorCode (int code))

  let rec parseSettings (header: FrameHeader) (payload: byte[]) =
    assert(header.``type`` = 4uy)
    // Receipt of a SETTINGS frame with the ACK flag set and a length field value other
    // than 0 MUST be treated as a connection error
    let ack = header.flags &&& 0x1uy = 0x1uy
    // RFC 7540 §6.5: SETTINGS payload length MUST be a multiple of 6 octets.
    if payload.Length % 6 <> 0 then
      failwithf "Invalid SETTINGS frame length: %d (must be a multiple of 6)" payload.Length
    Settings (ack, applySettingsPayload defaultSetting payload)

  /// Apply the parameters of a SETTINGS payload to `current`; parameters the
  /// frame does not carry keep their values (RFC 9113 §6.5.3: each frame
  /// updates only what it lists).
  and applySettingsPayload (current: Settings) (payload: byte[]) =
    let mutable settings = current
    let mutable i = 0
    while i + 6 <= payload.Length do
      let idBytes = [| payload.[i + 1]; payload.[i] |] // network order -> host
      let settingIdentifier = BitConverter.ToUInt16(idBytes, 0)
      let valBytes = [| payload.[i + 5]; payload.[i + 4]; payload.[i + 3]; payload.[i + 2] |]
      let value = BitConverter.ToInt32(valBytes, 0)
      settings <-
        match settingIdentifier with
        | 1us -> setHeaderTableSize settings value
        | 2us -> setEnablePush settings (value = 1)
        | 3us -> setMaxConcurrentStreams settings (Some value)
        | 4us -> setInitialWindowSize settings value
        | 5us -> setMaxFrameSize settings value
        | 6us -> setMaxHeaderBlockSize settings (Some value)
        // RFC 7540 §6.5.2: unknown identifiers MUST be ignored.
        | _ -> settings
      i <- i + 6
    settings

  let parsePushPromise (header: FrameHeader) (payload: byte[]) =
    assert(header.``type`` = 5uy)
    let data = removePadding header payload
    let frameStreamIdData = Array.zeroCreate<byte> 4
    Array.Copy (data, 0, frameStreamIdData, 0, 4)
    let streamIdentifier = get31Bit frameStreamIdData
    // Skip the 4-byte promised-stream-id prefix; the remainder is the header
    // block fragment.
    let headerBlockFragment = Array.zeroCreate (data.Length - 4)
    Array.Copy(data, 4, headerBlockFragment, 0, data.Length - 4)
    PushPromise (streamIdentifier,headerBlockFragment)

  let parsePing (header: FrameHeader) (payload: byte[]) =
    assert(header.``type`` = 6uy)
    assert(header.length = 8)
    let ack = header.flags &&& 0x1uy = 0x1uy
    Ping (ack, payload)

  let parseGoAway (header: FrameHeader) (payload: byte[]) =
    assert(header.``type`` = 7uy)
    let idData = Array.zeroCreate<byte> 4
    Array.Copy (payload, 0, idData, 0, 4)
    let streamIdentifier = get31Bit idData
    Array.Copy (payload, 4, idData, 0, 4)
    let errorCode = BitConverter.ToUInt32 (checkEndianness idData, 0)
    GoAway (streamIdentifier,toErrorCode (int errorCode), Array.sub payload 8 (payload.Length - 8))

  let parseWindowUpdate (header: FrameHeader) (payload: byte[]) =
    assert(header.``type`` = 8uy)
    let idData = Array.zeroCreate<byte> 4
    Array.Copy (payload, 0, idData, 0, 4)
    let windowSizeIncrement = get31Bit idData
    WindowUpdate windowSizeIncrement

  let parseContinuation (header: FrameHeader) (payload: byte[]) =
    assert(header.``type`` = 9uy)
    Continuation payload

  let payloadDecoders : PayloadDecoder [] =
    [| parseData; parseHeaders; parsePriority; parseRstStream; parseSettings; parsePushPromise; parsePing;
       parseGoAway; parseWindowUpdate; parseContinuation |]

  let readFrame (facade:ConnectionFacade) = socket {
    let! header = readFrameHeader facade
    let! payload = readBytes facade (int header.length)
    let payload = payloadDecoders.[int header.``type``] header payload
    return header, payload
    }

  /// Read a frame header and its raw payload, without decoding the payload.
  /// Used by the connection's read loop so that frame-level validation
  /// (RFC 7540 §4.1/§4.2/§6.x) can run before the per-type parser, which
  /// otherwise asserts on malformed inputs.
  let readRawFrame (facade:ConnectionFacade) = socket {
    let! header = readFrameHeader facade
    let! payload = readBytes facade (int header.length)
    return header, payload
    }

  // ---------------------------------------------------------------------------
  // Frame-level validation (RFC 7540 §4.1, §4.2, §6.x)
  //
  // Before invoking a per-type parser, the dispatcher must reject frames that
  // violate generic invariants (oversized, malformed for their type, on an
  // illegal stream id). The outcome is one of:
  //   * Accept      — frame is well-formed; parse and dispatch normally.
  //   * IgnoreUnknown — RFC 7540 §4.1/§5.5: unknown frame types MUST be
  //                    silently ignored (payload discarded by the caller).
  //   * ConnError   — connection-level error: emit GOAWAY then close.
  //   * StreamError — stream-level error: emit RST_STREAM and continue.
  // ---------------------------------------------------------------------------

  type FrameValidation =
    | FvAccept
    | FvIgnoreUnknown
    | FvConnError of ErrorCode
    | FvStreamError of streamId: int32 * errorCode: ErrorCode

  /// Per-type validation that depends only on the header and the raw payload
  /// length. RST_STREAM additionally needs to know whether the stream is in
  /// the Idle state (i.e. never opened), which the caller provides through
  /// `isIdleStream`.
  let validateFrame (header: FrameHeader) (rawLen: int)
                    (maxFrameSize: int32)
                    (isIdleStream: int32 -> bool)
                    : FrameValidation =
    // RFC 7540 §4.2: frames whose length exceeds SETTINGS_MAX_FRAME_SIZE
    // (or that exceed any frame-specific limit) are a connection-level
    // FRAME_SIZE_ERROR.
    if rawLen > int maxFrameSize then
      FvConnError FrameSizeError
    else
    match header.``type`` with
    | 0uy -> // DATA
      // RFC 7540 §6.1: DATA frames MUST be associated with a stream.
      // RFC 7540 §5.1: receiving a DATA frame on a stream in the "idle"
      // state is a connection-level PROTOCOL_ERROR.
      if header.streamIdentifier = 0 then FvConnError ProtocolError
      elif isIdleStream header.streamIdentifier then FvConnError ProtocolError
      else FvAccept
    | 1uy -> // HEADERS
      // RFC 7540 §6.2: HEADERS frames MUST be associated with a stream.
      if header.streamIdentifier = 0 then FvConnError ProtocolError
      else FvAccept
    | 2uy -> // PRIORITY
      // RFC 7540 §6.3: stream id 0 is a connection PROTOCOL_ERROR; length
      // other than 5 is a stream-level FRAME_SIZE_ERROR.
      if header.streamIdentifier = 0 then FvConnError ProtocolError
      elif rawLen <> 5 then FvStreamError (header.streamIdentifier, FrameSizeError)
      else FvAccept
    | 3uy -> // RST_STREAM
      // RFC 7540 §6.4: stream id 0 → connection PROTOCOL_ERROR; length
      // other than 4 → connection FRAME_SIZE_ERROR; RST_STREAM on an idle
      // stream → connection PROTOCOL_ERROR.
      if header.streamIdentifier = 0 then FvConnError ProtocolError
      elif rawLen <> 4 then FvConnError FrameSizeError
      elif isIdleStream header.streamIdentifier then FvConnError ProtocolError
      else FvAccept
    | 4uy -> // SETTINGS
      // RFC 7540 §6.5: SETTINGS frames always apply to the whole connection
      // and MUST be sent on stream id 0; an ACK with a non-zero payload, or
      // a non-ACK whose length is not a multiple of 6, is FRAME_SIZE_ERROR.
      if header.streamIdentifier <> 0 then FvConnError ProtocolError
      elif (header.flags &&& 0x1uy) = 0x1uy && rawLen <> 0 then FvConnError FrameSizeError
      elif rawLen % 6 <> 0 then FvConnError FrameSizeError
      else FvAccept
    | 5uy -> // PUSH_PROMISE
      // RFC 7540 §6.6 / §8.2: servers MUST NOT receive PUSH_PROMISE from
      // clients (and SETTINGS_ENABLE_PUSH defaults to 1 only for the
      // server→client direction). Any inbound PUSH_PROMISE is a connection
      // PROTOCOL_ERROR.
      FvConnError ProtocolError
    | 6uy -> // PING
      // RFC 7540 §6.7: PING MUST be on stream id 0 and exactly 8 bytes.
      if header.streamIdentifier <> 0 then FvConnError ProtocolError
      elif rawLen <> 8 then FvConnError FrameSizeError
      else FvAccept
    | 7uy -> // GOAWAY
      // RFC 7540 §6.8: GOAWAY MUST be sent on stream id 0, and carries at
      // least a last-stream-id and an error code.
      if header.streamIdentifier <> 0 then FvConnError ProtocolError
      elif rawLen < 8 then FvConnError FrameSizeError
      else FvAccept
    | 8uy -> // WINDOW_UPDATE
      // RFC 7540 §6.9: WINDOW_UPDATE payload is exactly 4 bytes.
      // RFC 7540 §5.1: a WINDOW_UPDATE frame received on a stream in the
      // "idle" state is a connection-level PROTOCOL_ERROR. (A
      // WINDOW_UPDATE on stream id 0 is always connection-scoped.)
      if rawLen <> 4 then FvConnError FrameSizeError
      elif header.streamIdentifier <> 0
           && isIdleStream header.streamIdentifier then FvConnError ProtocolError
      else FvAccept
    | 9uy -> // CONTINUATION
      // RFC 7540 §6.10: CONTINUATION MUST be associated with a stream.
      if header.streamIdentifier = 0 then FvConnError ProtocolError
      else FvAccept
    | _ ->
      // RFC 7540 §4.1 / §5.5: implementations MUST ignore and discard any
      // frame that has a type that is unknown.
      FvIgnoreUnknown

  /// Checks on a DATA, HEADERS or PUSH_PROMISE payload that need its flags
  /// and bytes: the pad length must leave room for what precedes it (RFC 9113
  /// §6.1, §6.2, §6.6: padding as long as the payload is a PROTOCOL_ERROR),
  /// and a HEADERS frame with the PRIORITY flag must carry the 5-byte
  /// priority block. The parsers assumed both and failed with an exception,
  /// answered as INTERNAL_ERROR.
  let validatePadding (header: FrameHeader) (payload: byte[]) : ErrorCode option =
    match header.``type`` with
    | 0uy | 1uy | 5uy ->
      let padded = (header.flags &&& 0x8uy) = 0x8uy
      let fixedPart =
        match header.``type`` with
        | 1uy when (header.flags &&& 0x20uy) = 0x20uy -> 5
        | 5uy -> 4
        | _ -> 0
      if padded then
        if payload.Length < 1 then Some ProtocolError
        elif 1 + int payload.[0] + fixedPart > payload.Length then Some ProtocolError
        else None
      elif fixedPart > payload.Length then Some ProtocolError
      else None
    | _ -> None

  /// Validate the individual entries of a SETTINGS payload against the
  /// per-identifier rules in RFC 7540 §6.5.2. The decoded `parseSettings`
  /// helper discards out-of-range values silently (e.g. coerces
  /// SETTINGS_ENABLE_PUSH = 2 to `false`), so this validator works against
  /// the raw payload bytes before parsing.
  let validateSettingsValues (payload: byte[]) : Result<unit, ErrorCode> =
    let mutable err : ErrorCode option = None
    let mutable i = 0
    while i + 6 <= payload.Length && err.IsNone do
      let id =
        (int payload.[i] <<< 8) ||| (int payload.[i + 1])
      let value =
        ((uint32 payload.[i + 2]) <<< 24) |||
        ((uint32 payload.[i + 3]) <<< 16) |||
        ((uint32 payload.[i + 4]) <<< 8)  |||
        (uint32 payload.[i + 5])
      match id with
      | 2 ->
        // SETTINGS_ENABLE_PUSH: any value other than 0 or 1 is PROTOCOL_ERROR.
        if value > 1u then err <- Some ProtocolError
      | 4 ->
        // SETTINGS_INITIAL_WINDOW_SIZE: above 2^31-1 is FLOW_CONTROL_ERROR.
        if value > 2147483647u then err <- Some FlowControlError
      | 5 ->
        // SETTINGS_MAX_FRAME_SIZE: must be in [2^14, 2^24-1].
        if value < 16384u || value > 16777215u then err <- Some ProtocolError
      | _ -> ()
      i <- i + 6
    match err with
    | Some e -> Result.Error e
    | None -> Ok ()

  let writeFrameHeader (h: FrameHeader) (t:ITransport) = socket {
    let bytes = encodeFrameHeader h
    do! t.write(ByteSegment(bytes,0,bytes.Length))
    }

  /// Poke a 16-bit int into a byte array in network byte order (big-endian)
  let poke16 (arr : byte array) i w =
    arr.[i]     <- byte (w >>> 8)
    arr.[i+ 1]  <- byte w

  /// Poke a 32-bit int into a byte array in network byte order (big-endian)
  let poke32 (arr : byte array) i w =
    arr.[i]     <- byte (w >>> 0x18)
    arr.[i + 1] <- byte (w >>> 0x10)
    arr.[i + 2] <- byte (w >>> 8)
    arr.[i + 3] <- byte w

  let encodePriority priority =
    let arr = Array.zeroCreate<byte> 5
    poke32 arr 0 priority.streamIdentifier
    // RFC 7540 §6.3: the high bit of the stream-dependency field carries the
    // E (exclusive) flag.
    if priority.exclusive then
      arr.[0] <- arr.[0] ||| 0x80uy
    arr.[4] <- priority.weight - 1uy
    arr

  type EncodeInfo = { flags : byte; streamIdentifier: int32; padding : byte [] option}

  let encodeFramePayload (encodeInfo: EncodeInfo)= function
    | Data (bytes, flag) ->
      { length = bytes.Length; ``type`` = 0uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier} ,
      [ bytes ]
    | Headers(None, bytes) ->
      { length = bytes.Length; ``type`` = 1uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier} ,
      [ bytes ]
    | Headers(Some priority, bytes) ->
      { length = bytes.Length + 5; ``type`` = 1uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier} ,
      [ encodePriority priority ; bytes ]
    | Priority None ->
      { length = 0; ``type`` = 2uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier} ,
      [[||]]
    | Priority (Some priority) ->
       { length = 5; ``type`` = 2uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier} ,
       [encodePriority priority]
    | RstStream errorCode ->
      let b4 = Array.zeroCreate 4
      poke32 b4 0 (fromErrorCode errorCode)
      { length = 4; ``type`` = 3uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier } ,
      [ b4 ]
    | Settings (flag,settings) ->
      // Emit only settings that differ from the spec defaults and have an
      // actual value. Optional settings (None) are skipped entirely.
      let entries =
        [ if settings.headerTableSize <> 4096 then
            let arr = Array.zeroCreate<byte> 6
            poke16 arr 0 1
            poke32 arr 2 settings.headerTableSize
            yield arr
          if not settings.enablePush then
            let arr = Array.zeroCreate<byte> 6
            poke16 arr 0 2
            poke32 arr 2 0
            yield arr
          match settings.maxConcurrentStreams with
          | Some v ->
            let arr = Array.zeroCreate<byte> 6
            poke16 arr 0 3
            poke32 arr 2 v
            yield arr
          | None -> ()
          if settings.initialWindowSize <> 65535 then
            let arr = Array.zeroCreate<byte> 6
            poke16 arr 0 4
            poke32 arr 2 settings.initialWindowSize
            yield arr
          if settings.maxFrameSize <> 16384 then
            let arr = Array.zeroCreate<byte> 6
            poke16 arr 0 5
            poke32 arr 2 settings.maxFrameSize
            yield arr
          match settings.maxHeaderBlockSize with
          | Some v ->
            let arr = Array.zeroCreate<byte> 6
            poke16 arr 0 6
            poke32 arr 2 v
            yield arr
          | None -> () ]
      { length = entries.Length * 6; ``type`` = 4uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier } ,
      entries
    | PushPromise (i,bytes) ->
      let b4 = Array.zeroCreate 4
      poke32 b4 0 i
      { length = bytes.Length + 4; ``type`` = 5uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier } ,
      [ b4 ; bytes ]
    | Ping (flag,bytes) ->
      { length = bytes.Length; ``type`` = 6uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier } ,
      [ bytes]
    | GoAway (i,errorCode,bytes) ->
      let a4 = Array.zeroCreate 4
      let b4 = Array.zeroCreate 4
      poke32 a4 0 i
      poke32 b4 0 (fromErrorCode errorCode)
      { length = bytes.Length + 8; ``type`` = 7uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier } ,
      [ a4; b4; bytes]
    | WindowUpdate w ->
      let b4 = Array.zeroCreate 4
      poke32 b4 0 w
      { length = 4; ``type`` = 8uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier } ,
      [ b4 ]
    | Continuation bytes ->
      { length = bytes.Length; ``type`` = 9uy ; flags = encodeInfo.flags; streamIdentifier = encodeInfo.streamIdentifier } ,
      [ bytes ]

  let writeFrame encInfo (payload:FramePayload) (t:ITransport) = socket {
    let header,chunks = encodeFramePayload encInfo payload
    do! writeFrameHeader header t
    for bytes in chunks do
      do! t.write(ByteSegment(bytes,0,bytes.Length))
    }

  open System.Collections.Concurrent
  open System.IO
  open Hpack
  open Huffman.Decoding

  // How many entries can be stored in a dynamic table?
  let maxNumbers size = size / headerSizeMagicNumber

  let newDynamicTable maxsize (info:CodeInfo) =
    let maxN = maxNumbers maxsize
    let table = Array.create maxN {size = 0; token=tokenMax; headerValue="dummyValue"}
    new DynamicTable(info,table,maxN - 1,0,maxN,0,maxsize)

  open System.Collections.Generic

  let newDynamicRevIndex _ =
    Array.map (fun _ -> new Dictionary<HeaderValue,HIndex>()) [| minTokenIx .. maxStaticTokenIndex |]

  let newOtherRevIndex _ = new Dictionary<KeyValue,HIndex>()

  let newrevIndex _ = RevIndex (newDynamicRevIndex (), newOtherRevIndex())

  let newDynamicTableForEncoding (maxSize:int) =
    let info = EncodeInfo(newrevIndex (), None)
    newDynamicTable maxSize info

  /// A decoding table of `maxsiz` octets. `huftmpsiz` is no longer used:
  /// Huffman strings are decoded into a buffer sized for each one, so a
  /// header longer than a fixed buffer no longer fails the connection.
  let newDynamicTableForDecoding maxsiz (huftmpsiz : int) =
    newDynamicTable maxsiz (DecodeInfo(decodeSized, maxsiz))

  open Suave.Utils
  open System.Threading

  // ---------------------------------------------------------------------------
  // HTTP/2 stream state machine (RFC 7540 §5.1)
  //
  // Stream states and the transitions between them. Suave is server-side, so a
  // number of transitions (e.g. ReservedRemote ↔ a pushed response we receive)
  // never occur in normal operation; they're still encoded for completeness so
  // that the state machine can flag protocol errors when peers misbehave.
  // ---------------------------------------------------------------------------

  /// State of a single HTTP/2 stream. Mirrors the diagram in RFC 7540 §5.1.
  type StreamState =
    | Idle
    | ReservedLocal
    | ReservedRemote
    | Open
    | HalfClosedLocal
    | HalfClosedRemote
    | Closed

  /// Events that may transition a stream's state. `endStream` is the value of
  /// the END_STREAM flag on the frame that triggered the event.
  type StreamEvent =
    | RecvHeaders of endStream: bool
    | SendHeaders of endStream: bool
    | RecvData of endStream: bool
    | SendData of endStream: bool
    | RecvPushPromise
    | SendPushPromise
    | RecvRstStream
    | SendRstStream

  /// Apply a state event. Returns the new state on success, or an error code on
  /// protocol violation (per RFC 7540 §5.1 the listed responses are PROTOCOL_ERROR
  /// or STREAM_CLOSED). RST_STREAM and END_STREAM transitions to Closed are
  /// always permitted.
  let transitionStream (state: StreamState) (event: StreamEvent) : Result<StreamState, ErrorCode> =
    // RST_STREAM is permitted in every state except Idle; it always closes the
    // stream.
    match state, event with
    | Idle, RecvRstStream
    | Idle, SendRstStream ->
      // RFC 7540 §6.4: RST_STREAM on an idle stream is a connection PROTOCOL_ERROR.
      Result.Error ProtocolError
    | _, RecvRstStream
    | _, SendRstStream ->
      Ok Closed

    // Idle: only HEADERS or PUSH_PROMISE move us out.
    | Idle, RecvHeaders true  -> Ok HalfClosedRemote
    | Idle, RecvHeaders false -> Ok Open
    | Idle, SendHeaders true  -> Ok HalfClosedLocal
    | Idle, SendHeaders false -> Ok Open
    | Idle, SendPushPromise   -> Ok ReservedLocal
    | Idle, RecvPushPromise   ->
      // Servers don't accept PUSH_PROMISE from clients; clients don't expect
      // a promise to reserve a stream that's already past Idle. In either
      // direction this is a PROTOCOL_ERROR.
      Result.Error ProtocolError
    | Idle, _ ->
      // DATA on an idle stream is a PROTOCOL_ERROR.
      Result.Error ProtocolError

    // ReservedLocal (we promised to push this; we are about to send headers).
    | ReservedLocal, SendHeaders _ -> Ok HalfClosedRemote
    | ReservedLocal, _             -> Result.Error ProtocolError

    // ReservedRemote (the peer promised us a push). Client-side only — we
    // (the server) never enter this state in practice. Encoded for symmetry.
    | ReservedRemote, RecvHeaders _ -> Ok HalfClosedLocal
    | ReservedRemote, _             -> Result.Error ProtocolError

    // Open: any END_STREAM half-closes; otherwise no state change.
    | Open, RecvHeaders true | Open, RecvData true -> Ok HalfClosedRemote
    | Open, SendHeaders true | Open, SendData true -> Ok HalfClosedLocal
    | Open, _ -> Ok Open

    // HalfClosedLocal: we've sent END_STREAM. We may still receive DATA/HEADERS.
    // Receiving END_STREAM closes the stream.
    | HalfClosedLocal, RecvHeaders true | HalfClosedLocal, RecvData true -> Ok Closed
    | HalfClosedLocal, RecvHeaders false | HalfClosedLocal, RecvData false -> Ok HalfClosedLocal
    | HalfClosedLocal, SendData _ | HalfClosedLocal, SendHeaders _ ->
      // We've already half-closed locally — sending more data/headers is illegal.
      Result.Error StreamClosed
    | HalfClosedLocal, _ -> Result.Error ProtocolError

    // HalfClosedRemote: peer has sent END_STREAM. We may continue to send.
    | HalfClosedRemote, SendHeaders true | HalfClosedRemote, SendData true -> Ok Closed
    | HalfClosedRemote, SendHeaders false | HalfClosedRemote, SendData false -> Ok HalfClosedRemote
    | HalfClosedRemote, RecvData _ | HalfClosedRemote, RecvHeaders _ ->
      // The peer promised END_STREAM and is now sending more. STREAM_CLOSED.
      Result.Error StreamClosed
    | HalfClosedRemote, _ -> Result.Error ProtocolError

    // Closed: receiving more is STREAM_CLOSED; sending more is a local bug.
    | Closed, RecvHeaders _ | Closed, RecvData _ ->
      Result.Error StreamClosed
    | Closed, _ ->
      Result.Error ProtocolError

  // ---------------------------------------------------------------------------
  // HEADERS / CONTINUATION reassembly (RFC 7540 §6.10)
  //
  // A header block is a HEADERS or PUSH_PROMISE frame followed by zero or more
  // CONTINUATION frames on the same stream. END_HEADERS terminates. No other
  // frames may interleave; doing so is a connection PROTOCOL_ERROR.
  // ---------------------------------------------------------------------------

  let testEndHeaderFlag (flags: byte) = (flags &&& 0x4uy) = 0x4uy

  /// In-progress reassembly of a header block. `pending` accumulates the
  /// header-block fragments concatenated in receive order; `streamId` is the
  /// stream that owns it; `isPushPromise` records the origin (so the
  /// downstream HPACK consumer knows whether it's processing a request or
  /// a server-pushed response promise).
  type HeaderBlockReassembly =
    { streamId : int32
      isPushPromise : bool
      pending : byte[]
      endStream : bool }

  /// Result of feeding one frame into the reassembler.
  type ReassemblyResult =
    /// Header block is incomplete; keep collecting CONTINUATION frames.
    | NeedMore of HeaderBlockReassembly
    /// Header block is complete; the concatenated fragment is returned together
    /// with whether the originating frame had END_STREAM set.
    | Complete of streamId: int32 * isPushPromise: bool * fragment: byte[] * endStream: bool
    /// Reassembly failed; the connection MUST send GOAWAY with this code.
    | ReassemblyAbort of ErrorCode

  let private concat (a: byte[]) (b: byte[]) =
    let out = Array.zeroCreate (a.Length + b.Length)
    Array.Copy(a, 0, out, 0, a.Length)
    Array.Copy(b, 0, out, a.Length, b.Length)
    out

  /// Begin reassembly with a HEADERS or PUSH_PROMISE frame.
  let startHeaderBlock (h: FrameHeader) (fragment: byte[]) (isPushPromise: bool) (endStream: bool) : ReassemblyResult =
    if testEndHeaderFlag h.flags then
      Complete (h.streamIdentifier, isPushPromise, fragment, endStream)
    else
      NeedMore { streamId = h.streamIdentifier
                 isPushPromise = isPushPromise
                 pending = fragment
                 endStream = endStream }

  /// Feed a CONTINUATION frame (or any other frame, to detect interleaving).
  let feedContinuation (acc: HeaderBlockReassembly) (h: FrameHeader) (fragment: byte[]) : ReassemblyResult =
    if h.``type`` <> 9uy then
      // RFC 7540 §6.10: any frame other than CONTINUATION while a header block
      // is in flight is a connection PROTOCOL_ERROR.
      ReassemblyAbort ProtocolError
    elif h.streamIdentifier <> acc.streamId then
      // CONTINUATION must be on the same stream as the originating HEADERS.
      ReassemblyAbort ProtocolError
    else
      let combined = concat acc.pending fragment
      if testEndHeaderFlag h.flags then
        Complete (acc.streamId, acc.isPushPromise, combined, acc.endStream)
      else
        NeedMore { acc with pending = combined }

  // ---------------------------------------------------------------------------
  // Flow-control accounting (RFC 7540 §6.9)
  //
  // Each direction of every stream — and the connection as a whole — has a
  // receive window. Senders may not transmit more DATA octets than the smaller
  // of the connection window and the relevant stream window. WINDOW_UPDATE
  // frames replenish a window; the maximum window size is 2^31 − 1.
  // ---------------------------------------------------------------------------

  /// Maximum legal flow-control window size per RFC 7540 §6.9.1.
  let maxFlowControlWindow = 0x7fffffff

  // ---------------------------------------------------------------------------
  // HPACK / header-block defence-in-depth limits
  //
  // The HTTP/2 "header bomb" attack (https://blog.calif.io/p/codex-discovered-a-hidden-http2-bomb)
  // abuses HPACK's amplification: a handful of bytes on the wire — repeated
  // indexed-header references into a populated dynamic table, or unbounded
  // CONTINUATION chains — can expand into hundreds of megabytes of allocated
  // header strings on the server. We mitigate this with two complementary
  // caps:
  //
  //   * `defaultMaxHeaderListSize`         — RFC 7541 §4.1 size of the *decoded*
  //                                          header list. Advertised via
  //                                          SETTINGS_MAX_HEADER_LIST_SIZE so
  //                                          well-behaved peers stop sending
  //                                          oversized blocks; enforced by the
  //                                          HPACK decoder at decode time
  //                                          (HpackHeaderListTooLargeException).
  //   * `defaultMaxHeaderBlockReassemblyBytes` — hard cap on the *compressed*
  //                                          cumulative size of one
  //                                          HEADERS/CONTINUATION block. Stops
  //                                          an attacker from making us
  //                                          buffer-then-decode arbitrarily
  //                                          many CONTINUATION frames.
  //
  // Tripping either limit results in GOAWAY(ENHANCE_YOUR_CALM); a stream-level
  // reset is unsafe because the HPACK dynamic table may already be in a
  // partially-mutated state by the time the cap is hit.
  // ---------------------------------------------------------------------------

  /// Default cap (in bytes, RFC 7541 §4.1 accounting) on the decoded size of
  /// a single header list. Chosen to match Suave's HTTP/1.1 header-buffer
  /// heuristics and the de-facto industry default (Tomcat / IIS ~32 KiB).
  let defaultMaxHeaderListSize : int32 = 32768

  /// Hard cap on the cumulative *compressed* bytes of one header block
  /// (HEADERS + any CONTINUATION frames). HPACK can be denser than the
  /// uncompressed form (the whole point of indexed representations) so this
  /// is set to the decoded cap; combined with the per-block decoded check
  /// it leaves no path for an unbounded attacker accumulation.
  let defaultMaxHeaderBlockReassemblyBytes : int32 = defaultMaxHeaderListSize

  /// The most streams a client may have open on one HTTP/2 connection,
  /// advertised as SETTINGS_MAX_CONCURRENT_STREAMS. A stream the client has
  /// reset still counts while its handler runs, so opening and immediately
  /// resetting streams (the "rapid reset" attack, CVE-2023-44487) cannot run
  /// more handlers at once than this. A stream beyond it is refused with
  /// RST_STREAM(REFUSED_STREAM). Applies to every server in the process; set
  /// it before starting the server. Defaults to 100.
  let mutable maxConcurrentStreams = 100

  /// How many streams a client may reset, or have refused, on one connection
  /// within `abuseWindow` before the connection is closed with
  /// GOAWAY(ENHANCE_YOUR_CALM). Defaults to 200.
  let mutable maxStreamResetsPerWindow = 200

  /// How many frames that cost the server work without moving any request
  /// forward (PING, non-ACK SETTINGS, PRIORITY, frames of unknown type, and
  /// empty DATA or CONTINUATION frames that do not end anything) a client may
  /// send on one connection within `abuseWindow` before the connection is
  /// closed with GOAWAY(ENHANCE_YOUR_CALM). Defaults to 1000.
  let mutable maxNoProgressFramesPerWindow = 1000

  /// The period over which `maxStreamResetsPerWindow` and
  /// `maxNoProgressFramesPerWindow` are counted. Defaults to 10 seconds.
  let mutable abuseWindow = TimeSpan.FromSeconds 10.


  /// A mutable flow-control window. `available` is the number of DATA octets
  /// the holder may still send (for an outbound window) or receive (for an
  /// inbound window).
  type FlowControlWindow = { mutable available : int32 }

  let newFlowControlWindow (initial: int32) =
    { available = initial }

  /// Attempt to consume `n` octets from the window. Returns `true` on success
  /// (the window was decremented) or `false` if the window is too small.
  /// Callers that get `false` must block / queue the data until WINDOW_UPDATE
  /// arrives.
  ///
  /// A negative `n` is treated as a caller bug and returns `false` without
  /// mutating the window. Frame-level validation (parseFrameHeader, etc.)
  /// should already have rejected anything that could produce a negative
  /// length; this is defence in depth.
  let tryConsume (window: FlowControlWindow) (n: int32) : bool =
    if n < 0 then false
    elif window.available >= n then
      window.available <- window.available - n
      true
    else false

  /// Apply a WINDOW_UPDATE delta to a window. Per RFC 7540 §6.9.1:
  /// - a delta of 0 is a stream-level PROTOCOL_ERROR
  /// - causing the window to exceed 2^31 − 1 is FLOW_CONTROL_ERROR
  /// - a negative delta is illegal (WINDOW_UPDATE.windowSizeIncrement is unsigned 31-bit)
  let increment (window: FlowControlWindow) (delta: int32) : Result<unit, ErrorCode> =
    if delta <= 0 then
      // Combines RFC 7540 §6.9.1's two PROTOCOL_ERROR cases: delta = 0 is
      // explicitly illegal, and a negative delta can only arise from a peer
      // ignoring the unsigned-31-bit wire format.
      Result.Error ProtocolError
    else
      // Use int64 to detect overflow before assigning back to the int32 field.
      let next = int64 window.available + int64 delta
      if next > int64 maxFlowControlWindow then
        Result.Error FlowControlError
      else
        window.available <- int32 next
        Ok ()

  /// Apply the effect of a SETTINGS_INITIAL_WINDOW_SIZE change to a window.
  /// Per RFC 7540 §6.9.2: every active stream's window is adjusted by the
  /// signed difference between the old and new settings. If the resulting
  /// window would exceed the maximum, FLOW_CONTROL_ERROR.
  let applyInitialWindowSizeChange (window: FlowControlWindow) (oldInitial: int32) (newInitial: int32) : Result<unit, ErrorCode> =
    let delta = int64 newInitial - int64 oldInitial
    let next = int64 window.available + delta
    if next > int64 maxFlowControlWindow then
      Result.Error FlowControlError
    else
      window.available <- int32 next
      Ok ()

  // ---------------------------------------------------------------------------
  // HPACK response encoder (RFC 7541)
  //
  // The dispatch loop emits response HEADERS and trailing HEADERS blocks via
  // the full HPACK encoder in `Suave.Hpack`. Earlier versions of this file
  // carried a minimal "Literal Header Field with Incremental Indexing — New
  // Name" stop-gap because the full encoder had bugs in the response path
  // (`encodeString` mis-computed the Huffman length prefix, `useHuffman` was
  // a hard-coded constant, etc.). Those bugs are fixed (see the round-trip
  // tests in `Suave.Tests/Http2.fs` exercising Naive/Static/Linear with both
  // Huffman and literal forms) and the dispatch loop now uses the real
  // encoder against the per-connection encoder dynamic table — keeping the
  // peer's decoder state synchronised across header blocks on the same
  // connection.
  // ---------------------------------------------------------------------------

  /// Estimate a safe upper bound for the encoded byte length of `headers`.
  /// HPACK's worst case for a Linear-without-Huffman encoding of a single
  /// (name,value) pair is `1` (type byte) + `5` (length prefix for name) +
  /// `name` + `5` (length prefix for value) + `value` bytes; we round up to
  /// `name + value + 32` per header (matching `headerSizeMagicNumber`) and
  /// double that to leave headroom for any table-size-update prefix the
  /// encoder may emit on the first call.
  let estimateHpackBufferSize (headers: (string * string) list) : int =
    let raw =
      headers
      |> List.sumBy (fun (n, v) -> n.Length + v.Length + headerSizeMagicNumber)
    max 256 (raw * 2)

  /// Encode a list of (name, value) headers as a single HPACK header block
  /// using the per-connection encoder dynamic table. Uses `defaultEncodeStrategy`
  /// (Linear algorithm, no Huffman) which yields output that any compliant
  /// HPACK decoder — including the in-tree `Hpack.decodeHeader` — can parse.
  let encodeHpackHeaderBlock (dyntbl: DynamicTable) (headers: (string * string) list) : byte[] =
    let size = estimateHpackBufferSize headers
    Hpack.encodeHeader defaultEncodeStrategy size dyntbl headers

  // ---------------------------------------------------------------------------
  // Trailers (RFC 7540 §8.1, RFC 9113 §8.1)
  //
  // HTTP/2 carries trailers as a HEADERS frame with END_STREAM following the
  // last DATA frame on a stream. Trailers MUST NOT contain pseudo-header
  // fields (names beginning with ':'), connection-specific fields, or a `TE`
  // header value other than the literal "trailers" (case-insensitive).
  //
  // This module exposes:
  //   * a pure validator usable by both the dispatch loop (incoming trailers)
  //     and the serialiser (outgoing trailers),
  //   * a `Trailers.set`/`setMany` WebPart that records response trailers on
  //     `HttpContext.userState`. The HTTP/2 writer (when wired) consumes the
  //     recorded list via `Trailers.get`; under HTTP/1.x the recorded list is
  //     ignored (HTTP/1.1 trailers require chunked transfer encoding which
  //     Suave does not currently emit).
  // ---------------------------------------------------------------------------
  module Trailers =

    /// userState key under which response trailers are stored on the
    /// HttpContext. Public so that callers driving HttpResult directly (the
    /// HTTP/2 writer in particular) can locate the recorded trailers without
    /// adding a struct field to HttpResult.
    [<Literal>]
    let UserStateKey = "suave.http2.trailers"

    /// userState key under which trailers received on a request are surfaced
    /// once the dispatch loop has reassembled the trailing HEADERS block.
    [<Literal>]
    let RequestUserStateKey = "suave.http2.request-trailers"

    /// Connection-specific header fields that MUST NOT appear in a trailer
    /// block per RFC 7540 §8.1.2.2 / RFC 9113 §8.2.2. Comparison is
    /// case-insensitive (HTTP/2 requires lowercase on the wire but this
    /// validator is reused for outgoing trailers where casing may vary).
    let private connectionSpecificFields =
      [| "connection"; "proxy-connection"; "keep-alive"
         "transfer-encoding"; "upgrade" |]

    let private isConnectionSpecific (name: string) =
      connectionSpecificFields
      |> Array.exists (fun f -> System.String.Equals(name, f, System.StringComparison.OrdinalIgnoreCase))

    /// Validate a single trailer field. Returns `Ok ()` if the field is
    /// permitted as a trailer per RFC 7540 §8.1, or `Result.Error ProtocolError`
    /// otherwise. The malformed-trailer-block disposition is a stream-level
    /// PROTOCOL_ERROR (RFC 7540 §8.1.2 / §8.1.2.6).
    let validateField (name: string, value: string) : Result<unit, ErrorCode> =
      if isNull name || name.Length = 0 then
        Result.Error ProtocolError
      elif name.[0] = ':' then
        // Pseudo-headers are forbidden in trailers (RFC 7540 §8.1.2.1).
        Result.Error ProtocolError
      elif isConnectionSpecific name then
        // Connection-specific fields are forbidden in any HTTP/2 header block.
        Result.Error ProtocolError
      elif System.String.Equals(name, "te", System.StringComparison.OrdinalIgnoreCase) then
        // The only legal `TE` value in HTTP/2 is "trailers" (case-insensitive).
        if isNull value then Result.Error ProtocolError
        elif System.String.Equals(value.Trim(), "trailers", System.StringComparison.OrdinalIgnoreCase) then Ok ()
        else Result.Error ProtocolError
      else
        Ok ()

    /// Validate a list of trailer fields. Returns the first violation
    /// encountered, or `Ok ()` if all fields are permitted as trailers.
    let validate (fields: (string * string) list) : Result<unit, ErrorCode> =
      let rec loop = function
        | [] -> Ok ()
        | f :: rest ->
          match validateField f with
          | Ok () -> loop rest
          | err -> err
      loop fields

    /// Look up a list of (name, value) pairs that was previously stored on
    /// the context's userState under `key`. Returns the empty list if the
    /// dictionary is `null` (e.g. on a synthetic `HttpContext.empty`) or no
    /// entry has been recorded yet.
    let private readFields (key: string) (ctx: HttpContext) : (string * string) list =
      if isNull (box ctx.userState) then []
      else
        match ctx.userState.TryGetValue key with
        | true, (:? ((string * string) list) as ts) -> ts
        | _ -> []

    /// Get the response trailers previously recorded on the context, or an
    /// empty list if no trailers have been set. Order is preserved in the
    /// order they were added.
    let get (ctx: HttpContext) : (string * string) list =
      readFields UserStateKey ctx

    /// Get the request trailers (trailing HEADERS received after the DATA
    /// stream), or an empty list if no trailers were received. Populated by
    /// the HTTP/2 dispatch loop.
    let getRequest (ctx: HttpContext) : (string * string) list =
      readFields RequestUserStateKey ctx

    let private store (trailers: (string * string) list) (ctx: HttpContext) =
      // userState may legitimately be null on a synthetic context (e.g.
      // `HttpContext.empty`); in real request handling the runtime pools and
      // populates a Dictionary. Promote `null` to a fresh dictionary so the
      // public API is callable in either setting.
      let ctx =
        if isNull (box ctx.userState) then
          { ctx with userState = System.Collections.Generic.Dictionary<string, obj>() }
        else ctx
      if ctx.userState.ContainsKey UserStateKey then
        ctx.userState.[UserStateKey] <- box trailers
      else
        ctx.userState.Add(UserStateKey, box trailers)
      ctx

    /// Set (or replace) a single response trailer. Analogous to
    /// `Writers.setHeader`: a later call with the same name (case-insensitive)
    /// supersedes the earlier one. Under HTTP/1.x this is a no-op semantically
    /// — the trailer list is recorded but never emitted.
    let set (name: string) (value: string) : WebPart =
      fun ctx ->
        let existing = get ctx
        let filtered =
          existing
          |> List.filter (fun (n, _) -> not (System.String.Equals(n, name, System.StringComparison.OrdinalIgnoreCase)))
        let trailers = filtered @ [(name, value)]
        store trailers ctx |> succeed

    /// Set the entire response trailers list, replacing anything previously
    /// recorded. The list is not validated here; the HTTP/2 writer will run
    /// `validate` before emitting and treat a failure as a stream-level
    /// PROTOCOL_ERROR.
    let setMany (trailers: (string * string) list) : WebPart =
      fun ctx -> store trailers ctx |> succeed

  // ---------------------------------------------------------------------------
  // Server push (RFC 7540 §8.2)
  //
  // The server may push resources to the client by sending a PUSH_PROMISE on
  // the parent stream that reserves an even-numbered stream id, then sending
  // a HEADERS+DATA exchange on the promised stream as if the client had
  // requested it. Pushing is gated on the client's SETTINGS_ENABLE_PUSH
  // (default 1) and respects SETTINGS_MAX_CONCURRENT_STREAMS.
  //
  // Server push is deprecated in practice by major browsers but remains valid
  // in the RFC and is required for h2spec conformance. This module exposes the
  // public API (`push`) for recording a push intent on the response plus the
  // pure helpers consumed by the HTTP/2 writer.
  // ---------------------------------------------------------------------------
  module Push =

    /// A push intent recorded by a WebPart, consumed by the HTTP/2 writer
    /// (when wired) to emit a PUSH_PROMISE + the synthesised request exchange.
    /// `path` is the request-target (e.g. "/style.css"); `headers` is the
    /// additional request header block (`:method`, `:scheme`, `:authority`
    /// are filled in by the writer from the parent request).
    type PushPromise =
      { path : string
        headers : (string * string) list }

    /// userState key under which the list of recorded push promises lives on
    /// HttpContext. Stored as `PushPromise list` boxed once.
    [<Literal>]
    let UserStateKey = "suave.http2.push-promises"

    /// Return the push promises recorded on the context, in the order they
    /// were added. Empty if none. Tolerates a null `userState` (e.g. on a
    /// synthetic `HttpContext.empty`).
    let get (ctx: HttpContext) : PushPromise list =
      if isNull (box ctx.userState) then []
      else
        match ctx.userState.TryGetValue UserStateKey with
        | true, (:? (PushPromise list) as ps) -> ps
        | _ -> []

    let private store (promises: PushPromise list) (ctx: HttpContext) =
      // Promote a null userState to a fresh dictionary so the public WebPart
      // is callable on a synthetic context (in real request handling the
      // runtime always pools a Dictionary).
      let ctx =
        if isNull (box ctx.userState) then
          { ctx with userState = System.Collections.Generic.Dictionary<string, obj>() }
        else ctx
      if ctx.userState.ContainsKey UserStateKey then
        ctx.userState.[UserStateKey] <- box promises
      else
        ctx.userState.Add(UserStateKey, box promises)
      ctx

    /// Public WebPart: record a push intent for `path` with the given request
    /// header fragment. No-op under HTTP/1.x — the recorded list is consumed
    /// only by the HTTP/2 writer. Multiple calls append; identical paths are
    /// not deduplicated (a server may legitimately push the same path twice
    /// with different headers, and dedup is the writer's policy).
    let push (path: string) (headers: (string * string) list) : WebPart =
      fun ctx ->
        let existing = get ctx
        let promises = existing @ [ { path = path; headers = headers } ]
        store promises ctx |> succeed

    /// Honour the peer's SETTINGS_ENABLE_PUSH value. RFC 7540 §6.5.2:
    /// "Initial value: 1, which indicates that server push is permitted."
    /// If the client has never sent SETTINGS, callers should use
    /// `defaultSetting` whose `enablePush = true`.
    let canPush (peerSettings: Settings) : bool =
      peerSettings.enablePush

    /// Check whether starting another stream would respect the peer's
    /// SETTINGS_MAX_CONCURRENT_STREAMS. `currentActive` is the number of
    /// streams the server currently has Open or HalfClosed (per RFC 7540
    /// §5.1.2 the limit counts those states). When the peer has not advertised
    /// a limit (`None`), pushing is permitted.
    let withinMaxConcurrentStreams (currentActive: int) (maxConcurrent: int32 option) : bool =
      match maxConcurrent with
      | None -> true
      | Some m -> currentActive < int m

    /// Allocate the next promised stream id from a server-side counter.
    /// RFC 7540 §5.1.1: streams initiated by the server use even-numbered
    /// identifiers and the value 0x0 is reserved. Mutates the counter; the
    /// next call returns the next even id.
    ///
    /// Returns `None` if the counter would overflow the legal 31-bit space,
    /// in which case the caller MUST send a GOAWAY and stop creating streams.
    let nextPromisedStreamId (counter: int32 ref) : int32 option =
      // The first even id is 2; counter starts at 0 and is incremented by 2
      // before being returned so the first allocation yields 2.
      let next = !counter + 2
      if next <= 0 || next > 0x7fffffff then None
      else
        counter := next
        Some next

  // ---------------------------------------------------------------------------
  // SocketTask responses over HTTP/2
  //
  // A `SocketTask` writer (`Files.file`, `Stream.okStream`, `EventSource`,
  // `TransferEncoding.chunked`, user code calling `conn.transport.write`, …)
  // is written for HTTP/1.1: after the preamble it writes any remaining
  // header lines ("Content-Length: …"), the blank line that ends the header
  // block, and then the body — with HTTP/1.1 chunk framing when the response
  // carries `Transfer-Encoding: chunked`. When `writePreamble` is false it
  // writes the status line too.
  //
  // `ResponseParser` reads that byte stream back and yields the parts HTTP/2
  // needs: the extra header lines (merged into the HEADERS frame) and the
  // de-chunked body (sent as DATA frames). `Http2Connection` feeds it from a
  // per-stream `ITransport`.
  // ---------------------------------------------------------------------------
  module Http1Adapter =

    /// Connection-specific header fields that are meaningful only to an
    /// HTTP/1.x connection and MUST NOT appear in an HTTP/2 message
    /// (RFC 9113 §8.2.2).
    let isConnectionSpecificHeader (name: string) =
      let eq (s: string) = System.String.Equals(name, s, System.StringComparison.OrdinalIgnoreCase)
      eq "connection" || eq "keep-alive" || eq "proxy-connection"
      || eq "transfer-encoding" || eq "upgrade"

    /// True if the headers declare `Transfer-Encoding: chunked`.
    let isChunked (headers: (string * string) list) =
      headers
      |> List.exists (fun (n, v) ->
        System.String.Equals(n, "transfer-encoding", System.StringComparison.OrdinalIgnoreCase)
        && v.Split(',')
           |> Array.exists (fun t ->
             System.String.Equals(t.Trim(), "chunked", System.StringComparison.OrdinalIgnoreCase)))

    /// Build the HTTP/2 response header list for `status` from HTTP/1.x style
    /// headers: drops connection-specific fields, and `content-length` when
    /// the body was chunked (its length was never declared).
    let toHttp2Headers (status: int) (headers: (string * string) list) =
      let chunked = isChunked headers
      let keep (n: string, _) =
        not (isConnectionSpecificHeader n)
        && not (chunked && System.String.Equals(n, "content-length", System.StringComparison.OrdinalIgnoreCase))
      (":status", string status) :: List.filter keep headers

    /// Something the parser extracted from the HTTP/1.1 byte stream.
    type ResponsePart =
      /// The header block ended: the status from a status line (only when the
      /// writer wrote one) and the header lines it contained, in order.
      | Head of status: int option * headers: (string * string) list
      /// Body bytes, with any chunk framing removed.
      | Body of byte[]

    type private Phase =
      | HeadLines
      | ChunkSize
      | ChunkData of remaining: int64
      | ChunkDataEnd
      | ChunkTrailers
      | Identity
      | Finished

    /// Cap on the header bytes a writer may emit before the blank line.
    let maxHeadBytes = 64 * 1024

    /// Incremental parser for the bytes a `SocketTask` writes. `chunked` says
    /// whether the response headers already declare chunked encoding;
    /// `expectStatusLine` is true when the writer also writes the status line
    /// (`writePreamble = false`). Not thread-safe; feed it in write order.
    /// Malformed input raises an exception.
    type ResponseParser(chunked: bool, expectStatusLine: bool) =
      let mutable chunked = chunked
      let mutable phase = HeadLines
      let mutable firstLine = true
      let mutable status : int option = None
      let mutable headBytes = 0
      let headers = ResizeArray<string * string>()
      // Holds a partial line (head, chunk size, chunk terminator or trailer).
      let line = new System.IO.MemoryStream()

      let takeLine () =
        let bytes = line.ToArray()
        line.SetLength 0L
        let s = System.Text.Encoding.UTF8.GetString bytes
        if s.EndsWith "\r" then s.Substring(0, s.Length - 1) else s

      let endOfHead (parts: ResizeArray<ResponsePart>) =
        let hs = List.ofSeq headers
        if isChunked hs then chunked <- true
        parts.Add(Head(status, hs))
        phase <- if chunked then ChunkSize else Identity

      let headLine (parts: ResizeArray<ResponsePart>) (s: string) =
        if s.Length = 0 then
          endOfHead parts
        elif firstLine && expectStatusLine && s.StartsWith("HTTP/", System.StringComparison.Ordinal) then
          // "HTTP/1.1 200 OK"
          match s.Split([| ' ' |], 3, System.StringSplitOptions.RemoveEmptyEntries) with
          | [| _; code |] | [| _; code; _ |] ->
            match System.Int32.TryParse code with
            | true, c -> status <- Some c
            | _ -> failwithf "malformed status line: %s" s
          | _ -> failwithf "malformed status line: %s" s
        else
          let colon = s.IndexOf ':'
          if colon <= 0 then failwithf "malformed header line: %s" s
          headers.Add((s.Substring(0, colon).Trim(), s.Substring(colon + 1).Trim()))
        firstLine <- false

      /// Whether the blank line ending the header block has been seen.
      member _.HeadComplete = match phase with HeadLines -> false | _ -> true

      /// Feed the next bytes written by the writer; returns what they completed.
      member _.Feed(data: byte[]) : ResizeArray<ResponsePart> =
        let parts = ResizeArray<ResponsePart>()
        let mutable i = 0
        while i < data.Length do
          match phase with
          | Finished ->
            // Anything after the last chunk has nowhere to go.
            i <- data.Length
          | Identity ->
            parts.Add(Body(if i = 0 then data else Array.sub data i (data.Length - i)))
            i <- data.Length
          | ChunkData remaining ->
            let n = int (min remaining (int64 (data.Length - i)))
            parts.Add(Body(Array.sub data i n))
            i <- i + n
            let left = remaining - int64 n
            phase <- if left = 0L then ChunkDataEnd else ChunkData left
          | HeadLines | ChunkSize | ChunkDataEnd | ChunkTrailers ->
            let lf = System.Array.IndexOf(data, 10uy, i)
            let stop = if lf < 0 then data.Length else lf
            line.Write(data, i, stop - i)
            if phase = HeadLines then
              headBytes <- headBytes + (stop - i)
              if headBytes > maxHeadBytes then
                failwith "response header block too large"
            i <- if lf < 0 then data.Length else lf + 1
            if lf >= 0 then
              let s = takeLine ()
              match phase with
              | HeadLines -> headLine parts s
              | ChunkSize ->
                let sizeText =
                  let semi = s.IndexOf ';'
                  (if semi >= 0 then s.Substring(0, semi) else s).Trim()
                match System.Int64.TryParse(sizeText, System.Globalization.NumberStyles.AllowHexSpecifier, null) with
                | true, 0L -> phase <- ChunkTrailers
                | true, n when n > 0L -> phase <- ChunkData n
                | _ -> failwithf "malformed chunk size: %s" s
              | ChunkDataEnd -> phase <- ChunkSize
              | ChunkTrailers -> if s.Length = 0 then phase <- Finished
              | _ -> ()
        parts

      /// The writer is done. If it never ended its header block, the header
      /// lines seen so far form the head (a writer that wrote nothing at all
      /// yields an empty head).
      member _.Complete() : ResizeArray<ResponsePart> =
        let parts = ResizeArray<ResponsePart>()
        if phase = HeadLines then
          if line.Length > 0L then headLine parts (takeLine ())
          if phase = HeadLines then endOfHead parts
        parts

  type Message<'a> = Request of 'a | Stop

  // ---------------------------------------------------------------------------
  // Per-stream state (RFC 7540 §5)
  //
  // For each open stream we keep:
  //   * its lifecycle state (drives `transitionStream`)
  //   * a body buffer that DATA frames accumulate into
  //   * inbound/outbound flow-control windows
  //   * the decoded request header block (built once HEADERS+CONTINUATION ends)
  //   * a flag indicating whether END_STREAM has been received
  //   * a flag indicating whether the request has been dispatched to the
  //     webpart yet (so trailing HEADERS arriving after DATA don't re-dispatch)
  //
  // The header-block reassembly buffer lives at the connection level since
  // RFC 7540 §6.10 forbids interleaving frames between HEADERS and the final
  // CONTINUATION.
  // ---------------------------------------------------------------------------

  /// Per-stream bookkeeping inside an HTTP/2 connection.
  type StreamData = {
    mutable state           : StreamState
    /// Bytes received via DATA frames (final body once END_STREAM seen).
    bodyBuffer              : MemoryStream
    /// Receive window: octets WE may still receive on this stream.
    inboundWindow           : FlowControlWindow
    /// Send window: octets WE may still send on this stream.
    outboundWindow          : FlowControlWindow
    mutable outboundInitialWindow : int32
    /// Decoded request headers (built when the opening header block completes).
    mutable requestHeaders  : (string * string) list
    /// Trailing headers (set when a trailing HEADERS block completes).
    mutable trailers        : (string * string) list
    /// True once END_STREAM has been seen (request body is complete).
    mutable endStreamReceived : bool
    /// True once the request has been dispatched to the webpart so we
    /// don't double-dispatch on a trailing HEADERS block.
    mutable dispatched      : bool
    /// True while the request's handler runs and writes its response. The
    /// stream is kept in the stream table (and counts against
    /// `maxConcurrentStreams`) until it is closed and this is false.
    mutable handlerRunning  : bool
    /// Cancels the request's handler while it runs (null otherwise).
    mutable handlerCancel   : CancellationTokenSource
  }

  let newStreamData (peerInitialWindow: int32) (localInitialWindow: int32) =
    { state            = Idle
      bodyBuffer       = new MemoryStream()
      inboundWindow    = newFlowControlWindow localInitialWindow
      outboundWindow   = newFlowControlWindow peerInitialWindow
      outboundInitialWindow = peerInitialWindow
      requestHeaders   = []
      trailers         = []
      endStreamReceived = false
      dispatched       = false
      handlerRunning   = false
      handlerCancel    = null }

  /// Translate a list of decoded HPACK headers into the shape expected by
  /// `HttpRequest`: split the pseudo-headers (`:method`, `:path`,
  /// `:scheme`, `:authority`) out of the regular header list per RFC 7540
  /// §8.1.2.3 and validate that the mandatory request pseudo-headers are
  /// present.
  ///
  /// Returns `Ok (method, path, scheme, authority, regularHeaders)` on
  /// success, or `Result.Error ProtocolError` on a missing or repeated
  /// pseudo-header.
  let extractRequestPseudoHeaders (headers: (string * string) list)
      : Result<string * string * string * string * (string * string) list, ErrorCode> =
    let mutable methodH = None
    let mutable pathH = None
    let mutable schemeH = None
    let mutable authorityH = None
    let mutable seenRegular = false
    let mutable err : ErrorCode option = None
    let regular = ResizeArray<string * string>()
    for (name, value) in headers do
      if err.IsNone then
        // RFC 9113 §8.2.1: a field value containing CR, LF or NUL makes the
        // request malformed; passed on, it could split an HTTP/1.1 message.
        if not (ByteConstants.isValidFieldValue value) then
          err <- Some ProtocolError
        elif name.Length > 0 && name.[0] = ':' then
          if seenRegular then
            // RFC 7540 §8.1.2.1: pseudo-header fields MUST appear before
            // regular header fields.
            err <- Some ProtocolError
          else
            match name with
            | ":method"    when methodH.IsNone    -> methodH    <- Some value
            | ":path"      when pathH.IsNone      -> pathH      <- Some value
            | ":scheme"    when schemeH.IsNone    -> schemeH    <- Some value
            | ":authority" when authorityH.IsNone -> authorityH <- Some value
            // Duplicate or unknown pseudo-header.
            | _ -> err <- Some ProtocolError
        else
          seenRegular <- true
          // RFC 7540 §8.1.2: HTTP/2 header field names MUST be lowercase prior
          // to encoding in HTTP/2. A request or response containing uppercase
          // header field names MUST be treated as malformed (PROTOCOL_ERROR).
          let mutable hasUpper = false
          let mutable i = 0
          while i < name.Length && not hasUpper do
            let c = name.[i]
            if c >= 'A' && c <= 'Z' then hasUpper <- true
            i <- i + 1
          if hasUpper then
            err <- Some ProtocolError
          else
            // RFC 7540 §8.1.2.2: forbid connection-specific fields.
            match name with
            | "connection" | "proxy-connection" | "keep-alive"
            | "transfer-encoding" | "upgrade" ->
              err <- Some ProtocolError
            | "te" when value.Trim().ToLowerInvariant() <> "trailers" ->
              err <- Some ProtocolError
            | _ ->
              regular.Add((name, value))
    match err with
    | Some e -> Result.Error e
    | None ->
      match methodH, pathH, schemeH with
      | Some m, Some p, Some s ->
        // RFC 7540 §8.1.2.3: ":path" MUST NOT be empty for HTTP or HTTPS
        // URIs. (CONNECT requests omit ":path" entirely; if ":path" is
        // present on a CONNECT it still must not be empty.)
        if p.Length = 0 then
          Result.Error ProtocolError
        else
          // :authority is optional but recommended; default to empty string.
          let auth = defaultArg authorityH ""
          Ok (m, p, s, auth, List.ofSeq regular)
      | _ ->
        // Missing one of the mandatory pseudo-headers.
        Result.Error ProtocolError

  type Http2Connection(facade: ConnectionFacade) =

    let alive = ref true
    let closeEvent = new ManualResetEvent(false)
    // Cancelled when the connection ends or the server stops: every
    // handler's token is linked to it.
    let handlersCancel = new CancellationTokenSource()
    let writeQueue = new ConcurrentQueue<Frame>()

    let procQueue = new BlockingQueueAgent<Message<HttpRequest>>()

    // ---------------------------------------------------------------------------
    // Connection-level state.
    //
    // `peerSettings` holds the most recent SETTINGS frame we've received from
    // the client; until they send anything we use the RFC defaults
    // (`defaultSetting`). `streams` is the per-stream table. The pending
    // header-block reassembly lives at the connection level because RFC 7540
    // §6.10 forbids interleaving frames between HEADERS and CONTINUATION.
    // `writeMutex` serialises every transport write so concurrent stream
    // responses don't shuffle frame bytes.
    // ---------------------------------------------------------------------------

    let mutable peerSettings = defaultSetting
    // `localSettings` reflects what *we* advertise to the peer. We override
    // the RFC default for SETTINGS_MAX_HEADER_LIST_SIZE so peers know to
    // cap their header blocks, and so the in-tree HPACK decoder has an
    // explicit budget to enforce (defence against the HPACK bomb attack).
    let mutable localSettings =
      { defaultSetting with
          maxHeaderBlockSize = Some defaultMaxHeaderListSize
          maxConcurrentStreams = Some (max 1 maxConcurrentStreams) }
    // Read by response writers on other threads while the read loop adds and
    // removes streams, so it must be thread-safe. Closed streams are removed
    // once their handler has finished (see `tryPrune`).
    let streams = new ConcurrentDictionary<int32, StreamData>()
    let mutable pendingReassembly : HeaderBlockReassembly option = None
    let connectionInboundWindow = newFlowControlWindow defaultSetting.initialWindowSize
    // Ask a running handler to stop: its stream was reset, so nothing it
    // writes would reach the client. `CancelAsync` runs the handler's
    // cancellation on the thread pool, not on the read loop.
    let cancelHandler (s: StreamData) =
      match lock s (fun () -> s.handlerCancel) with
      | null -> ()
      | cts -> try cts.CancelAsync() |> ignore with :? ObjectDisposedException -> ()
    let cancelAllHandlers () =
      try handlersCancel.CancelAsync() |> ignore with :? ObjectDisposedException -> ()
    let connectionOutboundWindow = newFlowControlWindow defaultSetting.initialWindowSize
    // Guards the outbound windows: each stream's (outboundWindow,
    // outboundInitialWindow) pair and the connection window. Response
    // writers debit them while the read loop credits them on WINDOW_UPDATE,
    // so both sides must see and replace the pair as a unit.
    let outboundWindowLock = obj ()
    let writeMutex = new System.Threading.SemaphoreSlim(1, 1)
    let mutable highestClientStreamId = 0
    let mutable receivedGoAway = false
    // Set once the connection has ended (see `finish`). Checked under
    // `writeMutex` before every frame write, so a handler that is still
    // running when the connection is recycled cannot write to the socket of
    // the connection's next client.
    let mutable finished = false

    // Abuse accounting for the read loop (only touched from it): stream
    // resets and frames that make no progress, counted per `abuseWindow`.
    let mutable abuseWindowStart = Environment.TickCount64
    let mutable resetCount = 0
    let mutable noProgressCount = 0
    /// Count one reset (`isReset`) or no-progress frame; true once the
    /// connection has gone over its budget for the current window.
    let chargeAbuse (isReset: bool) =
      let now = Environment.TickCount64
      if now - abuseWindowStart >= int64 abuseWindow.TotalMilliseconds then
        abuseWindowStart <- now
        resetCount <- 0
        noProgressCount <- 0
      if isReset then
        resetCount <- resetCount + 1
        resetCount > maxStreamResetsPerWindow
      else
        noProgressCount <- noProgressCount + 1
        noProgressCount > maxNoProgressFramesPerWindow

    // The ids of the most recently pruned streams, so a HEADERS frame on one
    // of them is still answered as a frame on a closed stream (STREAM_CLOSED,
    // RFC 9113 §5.1) rather than as an unexpected id (PROTOCOL_ERROR).
    let recentlyClosed = HashSet<int32>()
    let recentlyClosedOrder = Queue<int32>()
    let rememberClosed (streamId: int32) =
      lock recentlyClosed (fun () ->
        if recentlyClosed.Add streamId then
          recentlyClosedOrder.Enqueue streamId
          if recentlyClosedOrder.Count > 1024 then
            recentlyClosed.Remove(recentlyClosedOrder.Dequeue()) |> ignore)
    let wasClosed (streamId: int32) =
      lock recentlyClosed (fun () -> recentlyClosed.Contains streamId)

    /// Remove a stream from the table once it is closed and its handler has
    /// finished. Its id stays used (`highestClientStreamId`), so frames that
    /// arrive for it later are treated as frames for a closed stream.
    let tryPrune (streamId: int32) (s: StreamData) =
      lock s (fun () ->
        if s.state = Closed && not s.handlerRunning then
          match streams.TryRemove streamId with
          | true, _ -> rememberClosed streamId
          | _ -> ())

    /// Change a stream's state under its lock; response writers and the read
    /// loop both move streams along.
    let setState (s: StreamData) (state: StreamState) =
      lock s (fun () -> s.state <- state)

    /// Apply `event` to a stream's state under its lock.
    let transition (s: StreamData) (event: StreamEvent) =
      lock s (fun () ->
        match transitionStream s.state event with
        | Ok newState ->
          s.state <- newState
          Ok newState
        | Result.Error e -> Result.Error e)

    // Outbound flow-control waiter (RFC 7540 §6.9). The writer in
    // `writeResponseOnStream` blocks on this TCS whenever either the
    // connection or stream send window is ≤ 0; receipt of a WINDOW_UPDATE
    // (or a SETTINGS_INITIAL_WINDOW_SIZE increase) calls `signalWindowUpdate`
    // which swaps in a fresh TCS and completes the old one, releasing
    // every awaiter so they can re-check the window.
    let mutable windowSignal =
      new TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)
    let signalWindowUpdate () =
      let fresh =
        new TaskCompletionSource<unit>(TaskCreationOptions.RunContinuationsAsynchronously)
      let prev = System.Threading.Interlocked.Exchange(&windowSignal, fresh)
      prev.TrySetResult(()) |> ignore

    /// Lookup or create a stream entry. Creating a new entry validates that
    /// the stream id is a legal new peer-initiated id (odd, monotonically
    /// increasing) — RFC 7540 §5.1.1.
    let getOrCreateStream (streamId: int32) (isPeerInitiated: bool) : Result<StreamData, ErrorCode> =
      match streams.TryGetValue streamId with
      | true, s -> Ok s
      | _ ->
        // RFC 7540 §5.1.1: streams initiated by the client use odd-numbered
        // stream identifiers; the value 0x0 is reserved. New peer-initiated
        // streams MUST have a higher id than any previously opened stream.
        if isPeerInitiated then
          if streamId = 0 || streamId % 2 = 0 then
            Result.Error ProtocolError
          elif streamId <= highestClientStreamId then
            // A stream that was opened and has since been pruned is closed.
            if wasClosed streamId then Result.Error StreamClosed
            else Result.Error ProtocolError
          else
            highestClientStreamId <- streamId
            let s = newStreamData peerSettings.initialWindowSize localSettings.initialWindowSize
            streams.[streamId] <- s
            Ok s
        else
          let s = newStreamData peerSettings.initialWindowSize localSettings.initialWindowSize
          streams.[streamId] <- s
          Ok s

    member val encodeDynamicTable = newDynamicTableForEncoding defaultDynamicTableSize
    member val decodeDynamicTable = newDynamicTableForDecoding defaultDynamicTableSize 4096

    member x.read() : SocketOp<Frame> =
      readFrame facade

    /// Read the next frame as (header, raw payload bytes), without invoking
    /// a per-type decoder. The dispatcher runs `validateFrame` against the
    /// raw form first so that malformed inputs surface as proper
    /// GOAWAY/RST_STREAM frames instead of asserting inside a decoder.
    member x.readRaw() : SocketOp<FrameHeader * byte[]> =
      readRawFrame facade

    /// Like `readRaw`, but a frame longer than our SETTINGS_MAX_FRAME_SIZE is
    /// returned with a null payload without reading it: its declared length
    /// (up to 16 MiB) is never allocated.
    member private x.readRawBounded() : SocketOp<FrameHeader * byte[]> =
      socket {
        let! header = readFrameHeader facade
        if header.length > int localSettings.maxFrameSize then
          return header, null
        else
          let! payload = readBytes facade (int header.length)
          return header, payload
      }

    member x.write(encInfo,p:FramePayload) : SocketOp<unit> =
      writeFrame encInfo p facade.Connection.transport

    /// Serialise a single frame write through the connection's write mutex.
    /// Every outgoing frame goes through here so concurrent stream responses
    /// cannot interleave their frame bytes.
    member private x.writeFrameSerialized(encInfo: EncodeInfo, payload: FramePayload) = async {
      do! Async.AwaitTask (writeMutex.WaitAsync())
      try
        if not finished then
          let! _ = Async.AwaitTask ((x.write (encInfo, payload)).AsTask())
          ()
        return ()
      finally
        writeMutex.Release() |> ignore
    }

    /// HPACK-encode `headers` and write them as one HEADERS frame. Encoding
    /// happens under the write mutex: it mutates the connection's encoder
    /// dynamic table, so concurrent streams must encode in the same order
    /// their header blocks reach the wire (RFC 7541 §2.2).
    member private x.writeHeadersSerialized (streamId: int32) (headers: (string * string) list)
                                            (endStream: bool) = async {
      do! Async.AwaitTask (writeMutex.WaitAsync())
      try
        if finished then () else
        let block = encodeHpackHeaderBlock x.encodeDynamicTable headers
        // A block larger than the peer's SETTINGS_MAX_FRAME_SIZE goes out as
        // a HEADERS frame and CONTINUATION frames (RFC 9113 §6.10), with
        // nothing in between (we hold the write mutex). END_STREAM belongs on
        // the HEADERS frame, END_HEADERS on the last frame of the block.
        let maxFrame = max 1 peerSettings.maxFrameSize
        let chunk i = Array.sub block (i * maxFrame) (min maxFrame (block.Length - i * maxFrame))
        let frames = max 1 ((block.Length + maxFrame - 1) / maxFrame)
        for i in 0 .. frames - 1 do
          let last = i = frames - 1
          let fragment = if frames = 1 then block else chunk i
          let flags =
            let f = if last then setEndHeader 0uy else 0uy
            if i = 0 && endStream then setEndStream f else f
          let payload = if i = 0 then Headers(None, fragment) else Continuation fragment
          let! _ =
            Async.AwaitTask
              ((x.write ({ flags = flags; streamIdentifier = streamId; padding = None }, payload)).AsTask())
          ()
        return ()
      finally
        writeMutex.Release() |> ignore
    }

    /// True while `streamId` can still carry frames from us: the connection
    /// is alive and the stream has not been reset by either side.
    member private x.streamWritable (streamId: int32) =
      !alive &&
        match streams.TryGetValue streamId with
        | true, s -> s.state <> Closed
        | _ -> false

    /// Send `data` on `streamId` as DATA frames, chunked by the smaller of
    /// the peer's SETTINGS_MAX_FRAME_SIZE and the outbound flow-control
    /// windows (per-connection and per-stream). HEADERS are not
    /// flow-controlled; DATA is: when either window is ≤ 0 we block on
    /// `windowSignal` until a WINDOW_UPDATE / SETTINGS change replenishes it
    /// (RFC 7540 §6.9). The last frame carries END_STREAM when `endStream`.
    /// Returns false if the stream or the connection went away first.
    member private x.sendData (streamId: int32) (data: byte[]) (endStream: bool) : Async<bool> = async {
      if data.Length = 0 then
        if endStream && x.streamWritable streamId then
          do! x.writeFrameSerialized(
                { flags = setEndStream 0uy; streamIdentifier = streamId; padding = None },
                Data([||], true))
          return true
        else
          return x.streamWritable streamId
      else
        let maxFrameSize = max 1 peerSettings.maxFrameSize
        let mutable offset = 0
        let mutable aborted = false
        while offset < data.Length && not aborted do
          // Re-resolve the per-stream send window on each iteration so a
          // mid-body RST_STREAM (or connection teardown) is detected promptly
          // rather than continuing against a stale reference.
          match streams.TryGetValue streamId with
          | true, streamData when !alive && streamData.state <> Closed ->
            let streamWindow = streamData.outboundWindow
            // Capture the current signal BEFORE inspecting window state to
            // avoid a missed-wakeup race with the WindowUpdate handler.
            // If the signal fires after we capture and before we await, the
            // task is already completed and the await returns immediately;
            // we then re-loop and re-check the windows.
            let waiter = windowSignal
            let remaining = data.Length - offset
            // Read SETTINGS_INITIAL_WINDOW_SIZE once and use that value both
            // to compute the effective window and as the new baseline: a
            // SETTINGS frame applied in between is then still reflected later
            // as the difference from this baseline. The lock keeps the
            // WINDOW_UPDATE handler from crediting the pair mid-rebase.
            // Returns the chunk size to send, 0 to wait, or -1 on overflow.
            let chunkSize =
              lock outboundWindowLock (fun () ->
                let initial = peerSettings.initialWindowSize
                let streamAvailable = int64 streamWindow.available + int64 initial - int64 streamData.outboundInitialWindow
                if streamAvailable > int64 maxFlowControlWindow then -1
                else
                  let available =
                    if streamAvailable <= 0L then 0
                    else min connectionOutboundWindow.available (int32 streamAvailable)
                  if available <= 0 then 0
                  else
                    let chunkSize = min remaining (min available maxFrameSize)
                    // Debit both windows. They can legitimately reach 0 after
                    // this; they only go negative via SETTINGS_INITIAL_WINDOW_SIZE
                    // changes (RFC 7540 §6.9.2), not via send accounting.
                    connectionOutboundWindow.available <- connectionOutboundWindow.available - chunkSize
                    streamData.outboundInitialWindow <- initial
                    streamWindow.available <- int32 streamAvailable - chunkSize
                    chunkSize)
            if chunkSize < 0 then
              do! x.sendGoAwayAndStop FlowControlError
              aborted <- true
            elif chunkSize = 0 then
              do! Async.AwaitTask waiter.Task
            else
              let chunk =
                if offset = 0 && chunkSize = data.Length then data
                else Array.sub data offset chunkSize
              offset <- offset + chunkSize
              let isLast = endStream && offset >= data.Length
              do! x.writeFrameSerialized(
                    { flags = (if isLast then setEndStream 0uy else 0uy)
                      streamIdentifier = streamId; padding = None },
                    Data(chunk, isLast))
          | _ ->
            // Stream was reset or the connection closed under us — stop
            // emitting silently.
            aborted <- true
        return not aborted
    }

    /// Close our side of `streamId` after the body: a trailing HEADERS frame
    /// with END_STREAM when there are trailers, otherwise an empty DATA frame
    /// with END_STREAM.
    member private x.finishStream (streamId: int32) (trailers: (string * string) list) = async {
      if not (List.isEmpty trailers) then
        // Validate first; invalid trailers are dropped rather than emitted
        // (the caller's WebPart bug shouldn't kill the connection).
        match Trailers.validate trailers with
        | Ok () -> do! x.writeHeadersSerialized streamId trailers true
        | Result.Error _ ->
          let! _ = x.sendData streamId [||] true
          ()
      else
        let! _ = x.sendData streamId [||] true
        ()
    }

    /// Write a `SocketTask` response on `streamId`. The task gets its own
    /// `Connection` whose transport parses what the HTTP/1.1-oriented writer
    /// produces (see `Http1Adapter`): the header lines it writes join the
    /// HEADERS frame, sent once its header block ends, and the de-chunked
    /// body becomes flow-controlled DATA frames.
    member private x.writeSocketTaskResponse (streamId: int32) (response: HttpResult)
                                             (writer: Connection * HttpResult -> Task<unit>)
                                             (trailers: (string * string) list) = async {
      let parser =
        Http1Adapter.ResponseParser(Http1Adapter.isChunked response.headers,
                                    expectStatusLine = not response.writePreamble)
      let hasTrailers = not (List.isEmpty trailers)
      let mutable headSent = false
      // Set once the stream can no longer be written: reset by the peer,
      // connection gone, or the writer produced something unparseable.
      let mutable stopped = false
      let mutable malformed = false

      let sendHead (status: int option) (extra: (string * string) list) (endStream: bool) = async {
        let headers =
          Http1Adapter.toHttp2Headers
            (defaultArg status response.status.code)
            (response.headers @ extra)
        headSent <- true
        if x.streamWritable streamId then
          do! x.writeHeadersSerialized streamId headers endStream
        else
          stopped <- true
      }

      let emit (parts: ResizeArray<Http1Adapter.ResponsePart>) = async {
        for part in parts do
          if not stopped then
            match part with
            | Http1Adapter.Head (status, extra) ->
              do! sendHead status extra false
            | Http1Adapter.Body data ->
              let! ok = x.sendData streamId data false
              if not ok then stopped <- true
      }

      let closedError = Result.Error (ConnectionError "HTTP/2 stream is closed")

      let transport =
        { new ITransport with
            member _.read _ =
              ValueTask<Result<int, Error>>(Result.Error (ConnectionError "HTTP/2 response stream is write-only"))
            member _.write (buf: Memory<byte>) =
              if stopped then ValueTask<Result<unit, Error>>(closedError)
              else
                // Copy now: callers reuse their buffer (e.g. the lineBuffer)
                // as soon as the write completes.
                let parts =
                  try parser.Feed(buf.ToArray())
                  with _ ->
                    malformed <- true
                    stopped <- true
                    ResizeArray()
                if stopped then ValueTask<Result<unit, Error>>(closedError)
                elif parts.Count = 0 then ValueTask<Result<unit, Error>>(Ok ())
                else
                  ValueTask<Result<unit, Error>>(
                    task {
                      do! emit parts
                      return if stopped then closedError else Ok ()
                    })
            member _.flush () = ValueTask<Result<unit, Error>>(Ok ())
            // Shutting down the socket would kill every stream on the
            // connection; ending this stream's writes is the closest match.
            member _.shutdown () = stopped <- true }

      let lineBuffer = Globals.BufferPool.rent facade.Connection.lineBuffer.Length
      let streamConnection =
        { facade.Connection with
            transport       = transport
            lineBuffer      = lineBuffer
            lineBufferCount = 0
            utf8Encoder     = System.Text.Encoding.UTF8.GetEncoder()
            isLongLived     = false }
      let mutable writerFailed = false
      try
        try
          do! Async.AwaitTask (writer (streamConnection, response))
          // Push out whatever the writer left in the line buffer.
          do! Async.AwaitTask (streamConnection.flush().AsTask())
        with ex ->
          writerFailed <- true
          Globals.writeMessage (sprintf "[Http2] SocketTask response on stream %d failed: %s" streamId ex.Message)
      finally
        Globals.BufferPool.returnArray lineBuffer true

      if writerFailed || malformed then
        do! x.resetStream streamId InternalError
      elif not stopped then
        let rest =
          try parser.Complete()
          with _ ->
            malformed <- true
            ResizeArray()
        if malformed then
          do! x.resetStream streamId InternalError
        else
          match List.ofSeq rest with
          | [ Http1Adapter.Head (status, extra) ] when not headSent ->
            // The writer never got past the header block: a body-less response.
            do! sendHead status extra (not hasTrailers)
            if hasTrailers && not stopped then
              do! x.finishStream streamId trailers
          | _ ->
            do! emit rest
            if not stopped then
              do! x.finishStream streamId trailers
    }

    /// Write a single HTTP/2 response (HEADERS + 0..n DATA + optional trailing
    /// HEADERS) on `streamId`, respecting `peerSettings.maxFrameSize` and the
    /// outbound flow-control windows. Setting trailers via `Trailers.set` on
    /// the response context is honoured: when present, the final DATA frame
    /// does NOT set END_STREAM and a trailing HEADERS frame with END_STREAM
    /// is emitted after the body.
    member x.writeResponseOnStream (streamId: int32) (response: HttpResult)
                                   (trailers: (string * string) list) = async {
      match response.content with
      | SocketTask writer ->
        do! x.writeSocketTaskResponse streamId response writer trailers
      | content ->
        // A response to HEAD, and a 1xx, 204 or 304 response, has no body
        // (RFC 9110 §6.4.1); it used to be sent anyway.
        let isHead =
          match streams.TryGetValue streamId with
          | true, s -> s.requestHeaders |> List.exists (fun (n, v) -> n = ":method" && v = "HEAD")
          | _ -> false
        let code = response.status.code
        let bodyAllowed = not isHead && code >= 200 && code <> 204 && code <> 304
        // Body bytes (empty for NullContent).
        let bodyBytes =
          match content with
          | Bytes bs when bodyAllowed -> bs
          | _ -> [||]
        let hasTrailers = not (List.isEmpty trailers)
        let bodyHasData = bodyBytes.Length > 0

        // HEADERS can only carry END_STREAM when there's no body and no
        // trailers. Connection-specific headers are dropped
        // (RFC 9113 §8.2.2).
        let headers = Http1Adapter.toHttp2Headers response.status.code response.headers
        do! x.writeHeadersSerialized streamId headers (not bodyHasData && not hasTrailers)

        if bodyHasData then
          let! ok = x.sendData streamId bodyBytes (not hasTrailers)
          if ok && hasTrailers then
            do! x.finishStream streamId trailers
        elif hasTrailers then
          do! x.finishStream streamId trailers

      // Bookkeeping: mark our send-side as closed for this stream.
      match streams.TryGetValue streamId with
      | true, s -> transition s (SendHeaders true) |> ignore
      | _ -> ()
    }

    /// Send a connection-level GOAWAY and stop the read loop. Idempotent.
    member x.sendGoAwayAndStop (errorCode: ErrorCode) = async {
      if !alive then
        alive := false
        try
          do! x.writeFrameSerialized(
                { flags = 0uy; streamIdentifier = 0; padding = None },
                GoAway(highestClientStreamId, errorCode, [||]))
        with _ -> ()
        closeEvent.Set() |> ignore
        // Release writers blocked on flow control; they see `alive` = false.
        signalWindowUpdate ()
    }

    /// Reset a single stream with the given error code. Stream-level
    /// failures don't tear down the connection.
    member x.resetStream (streamId: int32) (errorCode: ErrorCode) = async {
      try
        do! x.writeFrameSerialized(
              { flags = 0uy; streamIdentifier = streamId; padding = None },
              RstStream errorCode)
      with _ -> ()
      match streams.TryGetValue streamId with
      | true, s ->
        cancelHandler s
        setState s Closed
        tryPrune streamId s
      | _ -> ()
      signalWindowUpdate ()
    }

    /// Once a receive window (stream 0 is the connection) is down to half its
    /// initial size, give the client back everything it has used of it with
    /// one WINDOW_UPDATE. Batching keeps a stream of small DATA frames from
    /// costing two WINDOW_UPDATE frames each, and the client is never left
    /// with less than half a window.
    member private x.replenishInboundWindow (streamId: int32) (window: FlowControlWindow) (initial: int32) = async {
      let used = initial - window.available
      if used > 0 && used >= initial / 2 then
        increment window used |> ignore
        do! x.writeFrameSerialized(
              { flags = 0uy; streamIdentifier = streamId; padding = None },
              WindowUpdate used)
    }

    /// Answer a request whose body is larger than `maxContentLength` with 413
    /// and reset the stream (NO_ERROR: the response is complete, the client
    /// should stop sending, RFC 9113 §8.1). The request is never dispatched.
    member private x.refuseOversizedBody (streamId: int32) (stream: StreamData) = async {
      stream.dispatched <- true
      stream.bodyBuffer.SetLength 0L
      if x.streamWritable streamId then
        do! x.writeHeadersSerialized streamId [ ":status", "413" ] true
      do! x.resetStream streamId NoError
    }

    /// End the connection's use of the transport: no frame is written after
    /// this returns. Waits for a write in progress, shutting the transport
    /// down if it is stuck behind a client that does not read.
    member private x.finish () = async {
      alive := false
      cancelAllHandlers ()
      closeEvent.Set() |> ignore
      signalWindowUpdate ()
      let! acquired = Async.AwaitTask (writeMutex.WaitAsync(TimeSpan.FromSeconds 5.))
      if not acquired then
        try facade.shutdown() with _ -> ()
        do! Async.AwaitTask (writeMutex.WaitAsync())
      finished <- true
      writeMutex.Release() |> ignore
    }

    /// Run the request's handler (`runStream`) on the thread pool, so the
    /// read loop is not blocked by the WebPart or by flow-control waits
    /// inside `writeResponseOnStream`. Exceptions are logged: a failing
    /// WebPart must not bring down the whole connection.
    ///
    /// The handler runs with a cancellation token (`Async.CancellationToken`)
    /// that is cancelled when the stream is reset, by either side, or the
    /// connection ends or the server stops, so a handler need not run on
    /// for a response nobody will receive. The stream counts against
    /// `maxConcurrentStreams` until the handler has returned.
    member private x.startHandler (streamId: int32) (stream: StreamData) (webPart: WebPart) =
      let cts = CancellationTokenSource.CreateLinkedTokenSource handlersCancel.Token
      lock stream (fun () ->
        stream.handlerRunning <- true
        stream.handlerCancel <- cts)
      let finished () =
        lock stream (fun () ->
          stream.handlerRunning <- false
          stream.handlerCancel <- null)
        cts.Dispose()
        tryPrune streamId stream
      // Exactly one continuation runs, even when the token is cancelled
      // before the handler starts.
      Async.StartWithContinuations(
        async {
          do! Async.SwitchToThreadPool()
          return! x.runStream streamId stream webPart },
        (fun () -> finished ()),
        (fun ex ->
          finished ()
          Globals.writeMessage (sprintf "[Http2] stream dispatch failed: %s" ex.Message)),
        (fun _ -> finished ()),
        cts.Token)

    /// A response whose head could not be written safely (see
    /// `HttpOutput.invalidHeadField`) is replaced by the error handler's
    /// answer, or by a bare 500 when that answer is invalid too.
    member private x.checkedResponse (ctx: HttpContext) = async {
      match HttpOutput.invalidHeadField ctx.response with
      | null -> return ctx.response
      | field ->
        let ex = ArgumentException(sprintf "The response %s contains a character not allowed in an HTTP header" field)
        let! handled =
          async {
            try return! facade.Runtime.errorHandler ex "invalid response header" { ctx with response = HttpResult.empty }
            with _ -> return None
          }
        match handled with
        | Some h when isNull (HttpOutput.invalidHeadField h.response) -> return h.response
        | _ ->
          return { HttpResult.empty with
                     status = HTTP_500.status
                     content = Bytes (Globals.UTF8.GetBytes HTTP_500.message) }
    }

    member private x.runStream (streamId: int32) (stream: StreamData) (webPart: WebPart) = async {
      // RFC 7540 §8.1.2.6: if `content-length` is advertised, the sum of the
      // DATA frame payload lengths MUST equal that value. Otherwise the
      // request is malformed → stream-level PROTOCOL_ERROR.
      let contentLengthHeader =
        stream.requestHeaders
        |> List.tryFind (fun (n, _) -> System.String.Equals(n, "content-length", System.StringComparison.OrdinalIgnoreCase))
      let contentLengthMismatch =
        match contentLengthHeader with
        | Some (_, v) ->
          match System.Int64.TryParse(v.Trim()) with
          | true, cl -> cl <> stream.bodyBuffer.Length
          | _ -> true   // un-parseable content-length is itself malformed
        | None -> false
      if contentLengthMismatch then
        do! x.resetStream streamId ProtocolError
      else
      // Stash incoming request trailers (if any) for the webpart to read via
      // `Http2.Trailers.getRequest`.
      let incomingTrailers = stream.trailers
      match extractRequestPseudoHeaders stream.requestHeaders with
      | Result.Error err ->
        do! x.resetStream streamId err
      | Ok (methodName, path, _scheme, authority, regularHeaders) ->
        // Split path into rawPath + rawQuery.
        let rawPath, rawQuery =
          let qix = path.IndexOf '?'
          if qix < 0 then path, ""
          else path.Substring(0, qix), path.Substring(qix + 1)
        let bodyBytes = stream.bodyBuffer.ToArray()
        // A multipart/form-data body is parsed into `files` and
        // `multiPartFields`, as over HTTP/1.1; they were always empty. The
        // raw body stays in `rawForm`.
        let files = List<HttpUpload>()
        let fields = List<string * string>()
        let tempFiles = List<string>()
        let parseMultipart () =
          match regularHeaders |> List.tryFind (fun (n, _) -> n = "content-type") with
          | Some (_, ct) when ct.StartsWith("multipart/form-data", StringComparison.OrdinalIgnoreCase) ->
            try
              match MultipartBody.parse facade.Runtime ct bodyBytes files fields tempFiles with
              | Ok () -> None
              | Result.Error e -> Some e
            with ex -> Some ex.Message
          | _ -> None
        // With `Globals.readRequestBodiesOnDemand` the multipart body is
        // parsed by `RequestBody.read`, or handed over by `tryStream`.
        let onDemand = Globals.readRequestBodiesOnDemand && bodyBytes.Length > 0
        let multipartError = if onDemand then None else parseMultipart ()
        let req =
          { HttpRequest.empty with
              httpVersion = "HTTP/2.0"
              binding     = facade.Runtime.matchedBinding
              rawMethod   = methodName
              rawPath     = rawPath
              rawQuery    = rawQuery
              rawHost     = authority
              rawForm     = bodyBytes
              headers     = ResizeArray<_>(regularHeaders)
              files           = files
              multiPartFields = fields }
        // Upload temp files are deleted once the response is written, as over
        // HTTP/1.1.
        use _deleteTempFiles =
          { new IDisposable with
              member _.Dispose() =
                for path in tempFiles do
                  try File.Delete path with _ -> () }
        match multipartError with
        | Some message ->
          let badRequest =
            { HttpResult.empty with
                status = HTTP_400.status
                content = Bytes (Globals.UTF8.GetBytes ("Bad Request: " + message)) }
          do! x.writeResponseOnStream streamId badRequest []
        | None ->
        let baseCtx =
          { request    = req
            userState  = Globals.DictionaryPool.Get()
            runtime    = facade.Runtime
            connection = facade.Connection
            response   = HttpResult.empty }
        // Surface request trailers on userState before the webpart runs.
        if not (List.isEmpty incomingTrailers) then
          baseCtx.userState.[Trailers.RequestUserStateKey] <- box incomingTrailers
        if onDemand then
          let mutable pending = true
          baseCtx.userState.[RequestBody.userStateKey] <-
            box { new RequestBody.IPendingBody with
                    member _.IsPending = pending
                    member _.ReadAll () =
                      pending <- false
                      match parseMultipart () with
                      | None -> Task.FromResult(Ok bodyBytes)
                      | Some message -> Task.FromResult(Result.Error (InputDataError (Some 400, "Bad Request: " + message)))
                    member _.OpenStream () =
                      pending <- false
                      (new MemoryStream(bodyBytes, false) :> Stream), Some (int64 bodyBytes.Length)
                    member _.ClosesConnection = false }
        let! result = webPart baseCtx
        match result with
        | Some ctx ->
          let outTrailers = Trailers.get ctx
          let! response = x.checkedResponse ctx
          do! x.writeResponseOnStream streamId response outTrailers
        | None ->
          // No web part matched: serve a 404.
          let notFound = { HttpResult.empty with status = HTTP_404.status }
          do! x.writeResponseOnStream streamId notFound []
    }

    /// Start the handler of a stream whose request is complete.
    member private x.dispatchStreamAsync (streamId: int32) (stream: StreamData) (webPart: WebPart) =
      // Marked here, on the read loop, so a second END_STREAM path can never
      // start a second handler, and the stream is never pruned while it runs.
      if not stream.dispatched then
        stream.dispatched <- true
        x.startHandler streamId stream webPart

    /// Process a completed header block. If the stream is in Idle / Open
    /// state and END_STREAM was set, dispatch immediately. If the block was
    /// a trailing block (the stream had already opened with body), record
    /// the fields as request trailers and (if END_STREAM) dispatch.
    member private x.completeHeaderBlock (streamId: int32) (fragment: byte[])
                                 (endStream: bool) (webPart: WebPart) = async {
      // A new stream beyond `maxConcurrentStreams` is refused. Its block is
      // still decoded first: skipping it would leave our HPACK dynamic table
      // out of step with the client's.
      if not (streams.ContainsKey streamId)
         && streamId % 2 = 1 && streamId > highestClientStreamId
         && streams.Count >= max 1 maxConcurrentStreams then
        let decodedOk =
          try
            decodeHeaderBounded x.decodeDynamicTable localSettings.maxHeaderBlockSize fragment |> ignore
            true
          with
          | HpackHeaderNameUppercaseException _ -> true
          | _ -> false
        if not decodedOk then
          do! x.sendGoAwayAndStop CompressionError
        else
          highestClientStreamId <- streamId
          rememberClosed streamId
          do! x.resetStream streamId RefusedStream
          if chargeAbuse true then
            do! x.sendGoAwayAndStop EnhanceYourCalm
      else
      match getOrCreateStream streamId true with
      | Result.Error err ->
        do! x.sendGoAwayAndStop err
      | Ok stream ->
        // RFC 7540 §5.1: HEADERS received on a stream in the "closed"
        // state is a connection-level STREAM_CLOSED error.
        if stream.state = Closed then
          do! x.sendGoAwayAndStop StreamClosed
        else
        // HPACK-decode the block. A `HpackHeaderNameUppercaseException` is
        // mapped to a stream-level PROTOCOL_ERROR (RFC 7540 §8.1.2: a request
        // containing uppercase header field names MUST be treated as
        // malformed). A `HpackHeaderListTooLargeException` is mapped to a
        // connection-level ENHANCE_YOUR_CALM (the dynamic table state is
        // partially updated when we abort decode, so the connection cannot
        // safely continue). Any other decode failure is a connection-level
        // COMPRESSION_ERROR (RFC 7540 §4.3).
        let decoded =
          try Ok (decodeHeaderBounded x.decodeDynamicTable
                                      localSettings.maxHeaderBlockSize
                                      fragment)
          with
          | HpackHeaderNameUppercaseException _ ->
            Result.Error (true, ProtocolError)
          | HpackHeaderListTooLargeException _ ->
            Result.Error (false, EnhanceYourCalm)
          | _ ->
            Result.Error (false, CompressionError)
        match decoded with
        | Result.Error (true, err) ->
          do! x.resetStream streamId err
        | Result.Error (false, err) ->
          do! x.sendGoAwayAndStop err
        | Ok headers ->
          let isTrailingBlock =
            // Trailers arrive after DATA on a stream that's already open.
            // The opening header block is the first one; subsequent blocks
            // on the same stream are trailers.
            not (List.isEmpty stream.requestHeaders)
          let event = if endStream then RecvHeaders true else RecvHeaders false
          match transition stream event with
          | Result.Error err ->
            do! x.resetStream streamId err
          | Ok _ ->
            if isTrailingBlock then
              // Trailers MUST come with END_STREAM (RFC 7540 §8.1).
              if not endStream then
                do! x.resetStream streamId ProtocolError
              else
                match Trailers.validate headers with
                | Result.Error err ->
                  do! x.resetStream streamId err
                | Ok () ->
                  stream.trailers <- headers
                  stream.endStreamReceived <- true
                  x.dispatchStreamAsync streamId stream webPart
            else
              stream.requestHeaders <- headers
              // A declared body larger than `maxContentLength` is refused
              // before any of it is received.
              let declaredTooLarge =
                headers |> List.exists (fun (n, v) ->
                  n = "content-length"
                  && (match Int64.TryParse(v.Trim()) with
                      | true, cl -> cl > int64 facade.Runtime.maxContentLength
                      | _ -> false))
              if declaredTooLarge then
                do! x.refuseOversizedBody streamId stream
              elif endStream then
                stream.endStreamReceived <- true
                x.dispatchStreamAsync streamId stream webPart
    }

    /// Apply a non-ACK SETTINGS frame from the peer and emit a SETTINGS-ACK.
    member x.applyPeerSettings (newSettings: Settings) = async {
      let oldInitial = peerSettings.initialWindowSize
      let newInitial = newSettings.initialWindowSize
      peerSettings <- newSettings
      if oldInitial <> newInitial then
        // An increase may unblock writers waiting on flow control; a decrease
        // cannot, but signalling is harmless (awaiters re-check the window).
        if newInitial > oldInitial then
          signalWindowUpdate ()
      // ACK
      do! x.writeFrameSerialized(
            { flags = setAck 0uy; streamIdentifier = 0; padding = None },
            Settings(true, defaultSetting))
    }

    /// Dispatch a single received frame.
    member private x.handleFrame (header: FrameHeader) (payload: FramePayload)
                                 (webPart: WebPart) = async {
      // While a header block is in flight, only CONTINUATION on the same
      // stream is legal (RFC 7540 §6.10).
      match pendingReassembly with
      | Some acc ->
        match payload with
        | Continuation fragment ->
          // Defence against unbounded CONTINUATION chains (HPACK bomb):
          // refuse to buffer more compressed header bytes than the
          // advertised cap. ENHANCE_YOUR_CALM (RFC 7540 §7) is the
          // intended signal for "you're using too many resources".
          if int64 acc.pending.Length + int64 fragment.Length
             > int64 defaultMaxHeaderBlockReassemblyBytes then
            pendingReassembly <- None
            do! x.sendGoAwayAndStop EnhanceYourCalm
          else
            match feedContinuation acc header fragment with
            | NeedMore acc' ->
              pendingReassembly <- Some acc'
            | Complete (streamId, _, frag, endStream) ->
              pendingReassembly <- None
              do! x.completeHeaderBlock streamId frag endStream webPart
            | ReassemblyAbort err ->
              do! x.sendGoAwayAndStop err
        | _ ->
          do! x.sendGoAwayAndStop ProtocolError
        return ()
      | None ->
        match payload with
        | Headers (priorityOpt, fragment) ->
          // RFC 7540 §5.3.1: a stream cannot depend on itself; this is a
          // stream-level PROTOCOL_ERROR. Abort header processing entirely
          // for this stream.
          match priorityOpt with
          | Some p when p.streamIdentifier = header.streamIdentifier ->
            do! x.resetStream header.streamIdentifier ProtocolError
          | _ ->
            // Reject an initial HEADERS fragment that already exceeds the
            // compressed-block cap (also a HPACK-bomb mitigation).
            if fragment.Length > defaultMaxHeaderBlockReassemblyBytes then
              do! x.sendGoAwayAndStop EnhanceYourCalm
            else
              let endStream = testEndStream header.flags
              if testEndHeaderFlag header.flags then
                do! x.completeHeaderBlock header.streamIdentifier fragment endStream webPart
              else
                pendingReassembly <-
                  Some { streamId = header.streamIdentifier
                         isPushPromise = false
                         pending = fragment
                         endStream = endStream }
        | Continuation _ ->
          // Continuation outside of a header block is a PROTOCOL_ERROR.
          do! x.sendGoAwayAndStop ProtocolError
        | Data (bytes, endStream) ->
          // RFC 7540 §6.1: DATA frames MUST be associated with a stream;
          // streamId 0x0 is a PROTOCOL_ERROR.
          if header.streamIdentifier = 0 then
            do! x.sendGoAwayAndStop ProtocolError
          else
            // Inbound flow control (RFC 9113 §6.9.1): the whole frame payload
            // counts, the Pad Length octet and the padding included. A client
            // that sends more than either window allows breaks the protocol:
            // over the connection window it is a connection error, over a
            // stream's window a stream error, both FLOW_CONTROL_ERROR. The
            // connection window is replenished whatever happens to the frame
            // (even discarded data used it up); the body cap, not the
            // window, bounds what we buffer.
            let flowLength = header.length
            if not (tryConsume connectionInboundWindow flowLength) then
              do! x.sendGoAwayAndStop FlowControlError
            else
            do! x.replenishInboundWindow 0 connectionInboundWindow defaultSetting.initialWindowSize
            match streams.TryGetValue header.streamIdentifier with
            | false, _ ->
              // A stream that is closed (and pruned): the data is discarded.
              do! x.resetStream header.streamIdentifier StreamClosed
            | true, stream ->
              let evt = if endStream then RecvData true else RecvData false
              if stream.dispatched && not stream.endStreamReceived then
                // Already refused (413): discard what the client still had
                // in flight.
                ()
              elif not (tryConsume stream.inboundWindow flowLength) then
                do! x.resetStream header.streamIdentifier FlowControlError
              elif stream.bodyBuffer.Length + int64 bytes.Length > int64 facade.Runtime.maxContentLength then
                do! x.refuseOversizedBody header.streamIdentifier stream
              else
              match transition stream evt with
              | Result.Error err ->
                do! x.resetStream header.streamIdentifier err
              | Ok newState ->
                if bytes.Length > 0 then
                  stream.bodyBuffer.Write(bytes, 0, bytes.Length)
                // Once END_STREAM is in the client sends nothing more on the
                // stream, so its window needs no credit.
                if not endStream then
                  do! x.replenishInboundWindow header.streamIdentifier stream.inboundWindow localSettings.initialWindowSize
                if endStream then
                  stream.endStreamReceived <- true
                  x.dispatchStreamAsync header.streamIdentifier stream webPart
                if newState = Closed then tryPrune header.streamIdentifier stream
        | Settings (ack, s) when not ack ->
          do! x.applyPeerSettings s
        | Settings (true, _) ->
          // Peer ACKed our SETTINGS — nothing to do beyond noting it.
          ()
        | Ping (false, payload) ->
          // PING MUST be answered with PING+ACK (RFC 7540 §6.7). The payload
          // length MUST be 8; the parser already enforces that via assert.
          if header.streamIdentifier <> 0 then
            do! x.sendGoAwayAndStop ProtocolError
          else
            do! x.writeFrameSerialized(
                  { flags = setAck 0uy; streamIdentifier = 0; padding = None },
                  Ping(true, payload))
        | Ping (true, _) ->
          // Our PING ACKed.
          ()
        | GoAway _ ->
          // Peer is shutting down. Drain by stopping the read loop.
          receivedGoAway <- true
          alive := false
          closeEvent.Set() |> ignore
          signalWindowUpdate ()
        | WindowUpdate inc ->
          let target =
            if header.streamIdentifier = 0 then Some (Choice1Of2 connectionOutboundWindow)
            else
              match streams.TryGetValue header.streamIdentifier with
              | true, s -> Some (Choice2Of2 s)
              | _ -> None
          match target with
          | None ->
            // WINDOW_UPDATE on an unknown stream — ignore (could be a
            // stream we already closed).
            ()
          | Some target ->
            let result =
              lock outboundWindowLock (fun () ->
                match target with
                | Choice1Of2 w ->
                  increment w inc
                | Choice2Of2 s ->
                  let initial = peerSettings.initialWindowSize
                  let next = int64 initial + int64 s.outboundWindow.available - int64 s.outboundInitialWindow + int64 inc
                  if inc <= 0 then Result.Error ProtocolError
                  elif next > int64 maxFlowControlWindow then Result.Error FlowControlError
                  else
                    s.outboundWindow.available <- int32 next
                    s.outboundInitialWindow <- initial
                    Ok ())
            match result with
            | Result.Error err when header.streamIdentifier = 0 ->
              do! x.sendGoAwayAndStop err
            | Result.Error err ->
              do! x.resetStream header.streamIdentifier err
            | Ok () ->
              // Wake any writer that is currently blocked on flow control
              // (RFC 7540 §6.9).
              signalWindowUpdate ()
        | RstStream _errorCode ->
          match streams.TryGetValue header.streamIdentifier with
          | true, s ->
            cancelHandler s
            setState s Closed
            tryPrune header.streamIdentifier s
          | _ -> ()
          // A writer blocked on this stream's window must notice the reset.
          signalWindowUpdate ()
          if chargeAbuse true then
            do! x.sendGoAwayAndStop EnhanceYourCalm
        | Priority (Some p) when p.streamIdentifier = header.streamIdentifier ->
          // RFC 7540 §5.3.1: a stream cannot depend on itself.
          do! x.resetStream header.streamIdentifier ProtocolError
        | Priority _ ->
          // RFC 7540 §6.3 / RFC 9113 §5.3.4 (deprecated): we ignore priority.
          ()
        | PushPromise _ ->
          // Servers MUST NOT receive PUSH_PROMISE (RFC 7540 §6.6).
          do! x.sendGoAwayAndStop ProtocolError
    }

    member x.send (r:HttpRequest) =
      Async.Start (procQueue.AsyncAdd <| Request r)

    member x.stop() =
      Async.Start (procQueue.AsyncAdd <| Stop)
      closeEvent.WaitOne() |> ignore

    member x.get() =
      procQueue.AsyncGet()

    /// Best-effort emit of a connection-level GOAWAY with the given error
    /// code prior to aborting the socket. Used by the preface mismatch
    /// paths (`start` / `startPriorKnowledge`) where we have a transport
    /// but no `Http2Connection` write mutex yet. Any failure writing the
    /// frame is intentionally swallowed: the socket may already be half-
    /// dead, and we still want the abort to propagate.
    member private x.bestEffortGoAway (errorCode: ErrorCode) : SocketOp<unit> =
      ValueTask<Result<unit, Error>>(
        task {
          try
            let encInfo =
              { flags = 0uy; streamIdentifier = 0; padding = None }
            let transport = facade.Connection.transport
            let! writeRes =
              (writeFrame encInfo
                 (GoAway(0, errorCode, [||]))
                 transport).AsTask()
            // Flush the transport so the GOAWAY bytes leave any
            // application-layer buffer (relevant for SslTransport) before
            // the caller follows up with `SocketOp.abort`, which tears
            // the socket down. For TCP this is a no-op since SendAsync
            // already pushed the data to the kernel.
            let! flushRes = transport.flush().AsTask()
            match writeRes, flushRes with
            | Ok (), Ok () -> ()
            | Result.Error e, _
            | _, Result.Error e ->
              // Surface the swallowed failure on stderr at debug level so
              // future preface-related regressions are observable. The
              // "best effort" contract is preserved: we still return Ok
              // and let `SocketOp.abort` propagate.
              if Globals.verbose then Globals.writeMessage (sprintf "[Http2] bestEffortGoAway: %A" e)
            return Ok ()
          with ex ->
            if Globals.verbose then Globals.writeMessage (sprintf "[Http2] bestEffortGoAway threw: %s" ex.Message)
            return Ok ()
        })

    /// Run the HTTP/2 connection-preface exchange (RFC 7540 §3.5):
    ///   * read the 24-byte client preface ("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n")
    ///   * send our own (potentially empty) SETTINGS frame as the server
    ///     connection preface
    member x.start () : SocketOp<unit> =
      socket {
        let! prefaceBytes = readBytes facade connectionPreface.Length
        // Compare as raw bytes — the preface is pure ASCII but going via
        // string conversion would obscure any non-ASCII bytes the client
        // might send and is also a needless allocation on the hot path.
        let expected = System.Text.Encoding.ASCII.GetBytes connectionPreface
        if prefaceBytes.Length <> expected.Length
           || not (System.Linq.Enumerable.SequenceEqual(prefaceBytes, expected)) then
          // RFC 7540 §3.5: emit a connection-level GOAWAY(PROTOCOL_ERROR)
          // before closing the socket so the peer sees a clean error
          // disposition rather than a bare FIN.
          do! x.bestEffortGoAway ProtocolError
          return! SocketOp.abort (InputDataError (None, "Invalid HTTP/2 connection preface"))
        else
          let encInfo = { flags = 0uy; streamIdentifier = 0; padding = None }
          do! x.write (encInfo, Settings(false, localSettings))
      }

    /// Read frames in a loop, dispatching each to `handleFrame`, until either
    /// our connection is torn down (GOAWAY sent/received) or the transport
    /// reports an error. Returns when the loop terminates so the caller can
    /// recycle the connection.
    member x.runReadLoop (webPart: WebPart) : Async<unit> = async {
      // Handlers run on their own tokens, so stopping the server must reach
      // them through `handlersCancel`.
      let! serverToken = Async.CancellationToken
      use _onServerStop = serverToken.Register(fun () -> cancelAllHandlers ())
      let mutable shouldRun = true
      while shouldRun && !alive do
        let! readResult = Async.AwaitTask ((x.readRawBounded()).AsTask())
        match readResult with
        | Ok (_, null) ->
          // RFC 9113 §4.2: larger than our SETTINGS_MAX_FRAME_SIZE. Refused
          // from its header, before its payload is allocated or read.
          do! x.sendGoAwayAndStop FrameSizeError
          shouldRun <- false
        | Ok (header, rawPayload) ->
          try
            // RFC 7540 §4.1/§4.2/§6.x frame-level validation runs against the
            // raw payload before any per-type decoder is invoked.
            // A client stream id above the highest one opened is idle; the
            // ones below it were opened (closed streams are pruned from the
            // table, so the table alone cannot tell).
            let isIdle id =
              if id % 2 = 1 then id > highestClientStreamId
              else not (streams.ContainsKey id)
            let action =
              validateFrame header rawPayload.Length
                            localSettings.maxFrameSize
                            isIdle
            // RFC 7540 §6.10: while a header block is in flight (HEADERS
            // or PUSH_PROMISE without END_HEADERS) the only legal next
            // frame is CONTINUATION on the same stream. Anything else —
            // including frame types we'd otherwise silently discard as
            // unknown — MUST be a connection-level PROTOCOL_ERROR.
            let action =
              match action with
              | FvIgnoreUnknown when pendingReassembly.IsSome
                                  && header.``type`` <> 9uy ->
                FvConnError ProtocolError
              | _ -> action
            // Frames that make the server work without moving a request
            // forward are budgeted (PING/SETTINGS/empty-frame floods,
            // CVE-2019-9512, CVE-2019-9515, CVE-2019-9518, and endless empty
            // CONTINUATION frames, CVE-2024-27316).
            let noProgress =
              match header.``type`` with
              | 0uy -> rawPayload.Length = 0 && not (testEndStream header.flags)
              | 2uy | 6uy -> true
              | 4uy -> (header.flags &&& 0x1uy) = 0uy
              | 9uy -> rawPayload.Length = 0 && not (testEndHeaderFlag header.flags)
              | 1uy | 3uy | 5uy | 7uy | 8uy -> false
              | _ -> true
            let action =
              if noProgress && (action = FvAccept || action = FvIgnoreUnknown) && chargeAbuse false then
                FvConnError EnhanceYourCalm
              else action
            match action with
            | FvIgnoreUnknown ->
              // Silently discard the payload (already consumed) and keep
              // reading. h2spec §4.1/§5.5 expects the next legitimate frame
              // (e.g. a PING) to be processed normally.
              ()
            | FvConnError err ->
              do! x.sendGoAwayAndStop err
              shouldRun <- false
            | FvStreamError (sid, err) ->
              do! x.resetStream sid err
            | FvAccept ->
              // For non-ACK SETTINGS frames, validate the individual setting
              // values (RFC 7540 §6.5.2) before parsing/applying.
              let mutable settingsValueErr : ErrorCode option = validatePadding header rawPayload
              if header.``type`` = 4uy
                 && (header.flags &&& 0x1uy) = 0uy then
                match validateSettingsValues rawPayload with
                | Result.Error err -> settingsValueErr <- Some err
                | Ok () -> ()
              match settingsValueErr with
              | Some err ->
                do! x.sendGoAwayAndStop err
                shouldRun <- false
              | None ->
                let payload =
                  if header.``type`` = 4uy && (header.flags &&& 0x1uy) = 0uy then
                    // A SETTINGS frame updates the peer's current settings.
                    Settings (false, applySettingsPayload peerSettings rawPayload)
                  else
                    payloadDecoders.[int header.``type``] header rawPayload
                do! x.handleFrame header payload webPart
          with ex ->
            // Defensive: any unhandled exception in dispatch becomes a
            // connection-level INTERNAL_ERROR.
            do! x.sendGoAwayAndStop InternalError
            shouldRun <- false
        | Result.Error _ ->
          // Transport-level read failure: stop. Don't try to GOAWAY since the
          // socket is likely already dead.
          alive := false
          shouldRun <- false
          closeEvent.Set() |> ignore
          signalWindowUpdate ()
      return ()
    }

    /// Build a synthetic stream-1 from the original h2c upgrade request and
    /// dispatch it to the webpart. RFC 7540 §3.2: stream 1 is implicitly
    /// half-closed from the client toward the server (the request body has
    /// been fully delivered as the HTTP/1.1 upgrade request).
    member x.dispatchUpgradeRequest (originalRequest: HttpRequest)
                                    (webPart: WebPart) : Async<unit> = async {
      // Seed the stream table with stream 1 in HalfClosedRemote state so the
      // response side can proceed.
      highestClientStreamId <- 1
      let stream =
        newStreamData peerSettings.initialWindowSize localSettings.initialWindowSize
      stream.state <- HalfClosedRemote
      stream.endStreamReceived <- true
      stream.requestHeaders <-
        // Translate the HTTP/1.1 request into pseudo-headers + regular
        // headers for trailer/header-validation symmetry.
        let pseudo =
          [ ":method", originalRequest.rawMethod
            ":scheme", "http"
            ":authority", originalRequest.rawHost
            ":path", originalRequest.rawPath +
                     (if originalRequest.rawQuery.Length > 0
                      then "?" + originalRequest.rawQuery
                      else "") ]
        let regular =
          originalRequest.headers
          |> Seq.filter (fun (n, _) ->
            let lname = n.ToLowerInvariant()
            // Drop the headers that drove the upgrade and the host header
            // (its content is now in :authority).
            lname <> "connection" && lname <> "upgrade"
            && lname <> "http2-settings" && lname <> "host")
          |> Seq.toList
        pseudo @ regular
      stream.bodyBuffer.Write(originalRequest.rawForm, 0, originalRequest.rawForm.Length)
      stream.dispatched <- true
      streams.[1] <- stream
      x.startHandler 1 stream webPart
    }

    /// Top-level entry point used by the h2c upgrade handler. Runs the
    /// connection preface, optionally dispatches a seeded upgrade request on
    /// stream 1, then enters the read/dispatch loop until the connection is
    /// closed.
    member x.run (originalRequest: HttpRequest option) (webPart: WebPart)
        : Async<Result<unit, Error>> = async {
      let! prefaceResult = Async.AwaitTask ((x.start()).AsTask())
      match prefaceResult with
      | Result.Error e -> return Result.Error e
      | Ok () ->
        match originalRequest with
        | Some req ->
          // Don't await dispatch: it may block on the WebPart. Start it on
          // the thread pool while the read loop concurrently services
          // SETTINGS/PING/etc. from the peer. Defensive exception handling
          // here keeps the connection alive when the WebPart throws: we
          // log to stderr but don't tear down the loop. (A future
          // improvement is to send RST_STREAM on stream 1 here.)
          Async.Start (async {
            try
              do! x.dispatchUpgradeRequest req webPart
            with ex ->
              Globals.writeMessage (sprintf "[Http2] upgrade-request dispatch failed: %s" ex.Message)
          })
        | None -> ()
        let! loop = Async.Catch (x.runReadLoop webPart)
        do! x.finish ()
        match loop with
        | Choice2Of2 ex ->
          System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(ex).Throw()
          return Ok ()
        | Choice1Of2 () -> return Ok ()
    }

    /// Run the HTTP/2 connection-preface exchange for prior-knowledge mode
    /// (RFC 7540 §3.4). The caller has already consumed the first 16 bytes
    /// of the 24-byte preface as an HTTP/1.1-looking request line
    /// ("PRI * HTTP/2.0\r\n") via the normal request-line reader. This
    /// method reads the remaining 8 preface bytes ("\r\nSM\r\n\r\n") and
    /// sends our own (potentially empty) SETTINGS frame as the server
    /// connection preface.
    member x.startPriorKnowledge () : SocketOp<unit> =
      socket {
        let remainder = "\r\nSM\r\n\r\n"
        let! tail = readBytes facade remainder.Length
        let expected = System.Text.Encoding.ASCII.GetBytes remainder
        if tail.Length <> expected.Length
           || not (System.Linq.Enumerable.SequenceEqual(tail, expected)) then
          // RFC 7540 §3.5: send GOAWAY(PROTOCOL_ERROR) before closing on
          // a malformed preface; see `start` for the same handling.
          do! x.bestEffortGoAway ProtocolError
          return! SocketOp.abort (InputDataError (None, "Invalid HTTP/2 connection preface"))
        else
          let encInfo = { flags = 0uy; streamIdentifier = 0; padding = None }
          do! x.write (encInfo, Settings(false, localSettings))
      }

    /// Top-level entry point used by the HTTP/2 prior-knowledge handler.
    /// The request-line portion of the preface has already been consumed
    /// by the HTTP/1.1 request-line reader; this runs the rest of the
    /// preface exchange and then enters the read/dispatch loop until the
    /// connection is closed.
    member x.runPriorKnowledge (webPart: WebPart) : Async<Result<unit, Error>> = async {
      let! prefaceResult = Async.AwaitTask ((x.startPriorKnowledge()).AsTask())
      match prefaceResult with
      | Result.Error e -> return Result.Error e
      | Ok () ->
        let! loop = Async.Catch (x.runReadLoop webPart)
        do! x.finish ()
        match loop with
        | Choice2Of2 ex ->
          System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(ex).Throw()
          return Ok ()
        | Choice1Of2 () -> return Ok ()
    }

    member x.writeResponseToFrame (response: HttpResult) = async {
      // Backward-compatible shim: writes the response on stream 1 with no
      // trailers. Retained because earlier code referenced it.
      do! x.writeResponseOnStream 1 response []
    }

    member x.writeLoop (ctxOuter : HttpContext) (webPart: WebPart) =
     async {
       // send a SETTINGS-ACK frame for any pre-loop client settings.
       let encInfo = { flags = 1uy (*ack*); streamIdentifier = 0;  padding = None}
       let! _ = Async.AwaitTask ((x.write (encInfo,Settings(true,defaultSetting))).AsTask())
       while !alive do
         let! a = x.get ()
         match a with
         | Request req ->
             let! r = webPart { ctxOuter with request = req}
             match r with
             | Some ctx ->
               do! x.writeResponseToFrame ctx.response
             | None ->
               return ()
         | Stop ->
           let encInfo = { flags = 0uy; streamIdentifier = 0;  padding = None}
           let! _ = Async.AwaitTask ((x.write (encInfo, GoAway(11,ErrorCode.NoError,[||]))).AsTask())
           alive := false
           closeEvent.Set() |> ignore
       }


  // ---------------------------------------------------------------------------
  // h2c upgrade (RFC 7540 §3.2)
  //
  // An HTTP/1.1 client requests an upgrade by sending:
  //   GET / HTTP/1.1
  //   Host: server.example.com
  //   Connection: Upgrade, HTTP2-Settings
  //   Upgrade: h2c
  //   HTTP2-Settings: <base64url-encoded SETTINGS payload>
  //
  // If the server accepts, it responds with:
  //   HTTP/1.1 101 Switching Protocols
  //   Connection: Upgrade
  //   Upgrade: h2c
  // and then begins speaking HTTP/2, with the original request becoming
  // stream 1 (implicitly half-closed from the client to the server).
  // ---------------------------------------------------------------------------
  module H2cUpgrade =

    open Suave.Operators

    /// Decode the base64url payload of an `HTTP2-Settings` header
    /// (RFC 7540 §3.2.1, RFC 7235 token68). Returns `None` for malformed input.
    /// Surrounding linear whitespace is tolerated: although token68 itself
    /// disallows whitespace, the header value can still arrive with
    /// surrounding LWS depending on upstream parsing.
    let decodeBase64Url (s: string) : byte[] option =
      try
        let trimmed = s.Trim()
        let normalised = trimmed.Replace('-', '+').Replace('_', '/')
        let padded =
          match normalised.Length % 4 with
          | 0 -> normalised
          | n -> normalised + System.String('=', 4 - n)
        Some (System.Convert.FromBase64String padded)
      with _ -> None

    /// Decode the `HTTP2-Settings` header value into a `Settings` record by
    /// reusing the wire-format SETTINGS parser. The base64url payload
    /// contains zero or more 6-octet (id,value) pairs — exactly the body of
    /// a SETTINGS frame, with no frame header — per RFC 7540 §3.2.1.
    let tryDecodeHttp2SettingsHeader (headerValue: string) : Settings option =
      match decodeBase64Url headerValue with
      | None -> None
      | Some bytes when bytes.Length % 6 <> 0 -> None
      | Some bytes ->
        // parseSettings expects a FrameHeader so it can fish out the ACK flag
        // (which is meaningless here — the header carries client SETTINGS)
        // and validate the length. Synthesise one with the right length.
        let synthHeader =
          { length = bytes.Length
            ``type`` = 4uy
            flags = 0uy
            streamIdentifier = 0 }
        try
          match parseSettings synthHeader bytes with
          | Settings (_, settings) -> Some settings
          | _ -> None
        with _ -> None

    /// The 101 Switching Protocols response sent to acknowledge an h2c
    /// upgrade. RFC 7540 §3.2 requires `Connection: Upgrade` and
    /// `Upgrade: h2c`; the body MUST be empty.
    let switchingProtocolsResponse : WebPart =
      Writers.setHeader "Connection" "Upgrade"
      >=> Writers.setHeader "Upgrade" "h2c"
      >=> Response.response HTTP_101 [||]

    /// The handler installed on `ConnectionFacade.Http2UpgradeHandler`. It
    /// owns the connection from the moment it is invoked: it writes the 101,
    /// marks the connection as long-lived (so the health checker leaves it
    /// alone), then runs the HTTP/2 connection-preface exchange before
    /// returning `Ok false` to break the HTTP/1.1 keep-alive loop.
    let handleUpgrade (facade: ConnectionFacade) (request: HttpRequest)
        : Task<Result<bool, Error>> =
      task {
        // Decode the client's SETTINGS hint up front; a malformed header is
        // a 400 Bad Request per RFC 7540 §3.2 (the client never gets to
        // become an HTTP/2 peer).
        let settingsHeaderValue =
          match request.header "http2-settings" with
          | Choice1Of2 v -> v
          | Choice2Of2 _ -> ""
        match tryDecodeHttp2SettingsHeader settingsHeaderValue with
        | None ->
          let httpOutput = new HttpOutput(facade.Connection, facade.Runtime)
          let! _ =
            httpOutput.run request
              (RequestErrors.BAD_REQUEST "Invalid HTTP2-Settings header")
          return Ok false
        | Some _clientSettings ->
          // Send the 101 over HTTP/1.1.
          let httpOutput = new HttpOutput(facade.Connection, facade.Runtime)
          let! _ = httpOutput.run request switchingProtocolsResponse
          // Mark the socket as long-lived so the keep-alive health checker
          // does not reap it while HTTP/2 is in use.
          facade.Connection.isLongLived <- true
          // Run the HTTP/2 connection: read the client preface, send our
          // SETTINGS, then enter the read/dispatch loop. The original
          // upgrade request becomes stream 1 (RFC 7540 §3.2: implicitly
          // half-closed from the client toward the server).
          let conn = Http2Connection(facade)
          let! runResult = conn.run (Some request) facade.Webpart
          match runResult with
          | Ok () -> return Ok false
          | Result.Error e -> return Result.Error e
      }

    /// Wire `handleUpgrade` into `ConnectionFacade.Http2UpgradeHandler`.
    /// Idempotent — safe to call from multiple bindings / restarts.
    let register () : unit =
      ConnectionFacade.Http2UpgradeHandler <- Some handleUpgrade

  // ---------------------------------------------------------------------------
  // h2c prior-knowledge (RFC 7540 §3.4)
  //
  // A client with prior knowledge that the server speaks HTTP/2 cleartext
  // opens the TCP connection and sends the 24-byte connection preface
  // ("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n") immediately, with no HTTP/1.1
  // negotiation. The server reads the preface, sends its own SETTINGS, and
  // proceeds with HTTP/2 framing.
  //
  // The first 16 bytes of the preface are syntactically a (bogus) HTTP/1.1
  // request line, so they pass through `ConnectionFacade.readRequest` and
  // are recognised there by `isHttp2PriorKnowledgePreface`. The handler
  // below picks up the connection at that point: it consumes the remaining
  // 8 preface bytes and runs the HTTP/2 connection loop.
  // ---------------------------------------------------------------------------
  module H2cPriorKnowledge =

    /// The handler installed on
    /// `ConnectionFacade.Http2PriorKnowledgeHandler`. It owns the
    /// connection from the moment it is invoked: it consumes the remainder
    /// of the preface, marks the connection long-lived, and runs the
    /// HTTP/2 read/dispatch loop. Returns `Ok false` to break the HTTP/1.1
    /// keep-alive loop in the facade.
    let handlePriorKnowledge (facade: ConnectionFacade) : Task<Result<bool, Error>> =
      task {
        facade.Connection.isLongLived <- true
        let conn = Http2Connection(facade)
        let! runResult = conn.runPriorKnowledge facade.Webpart
        match runResult with
        | Ok () -> return Ok false
        | Result.Error e -> return Result.Error e
      }

    /// Wire `handlePriorKnowledge` into
    /// `ConnectionFacade.Http2PriorKnowledgeHandler`. Idempotent — safe to
    /// call from multiple bindings / restarts.
    let register () : unit =
      ConnectionFacade.Http2PriorKnowledgeHandler <- Some handlePriorKnowledge
