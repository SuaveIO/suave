module Suave.Tests.Http2

open System
open System.IO

open Expecto

open Suave
open Suave.Operators
open Suave.Http2
open Suave.Hpack
open Suave.Huffman

/// Encode a frame header, decode it again, and the result must equal the input
/// for every kind of frame header (length, type, flags, stream identifier).
[<Tests>]
let frameHeaderTests (_ : SuaveConfig) =
  testList "Http2 frame header" [
    testCase "encode/decode round-trip" <| fun _ ->
      let original = { length = 1234; ``type`` = 3uy; flags = 5uy; streamIdentifier = 16777215 }
      let encoded = encodeFrameHeader original
      Expect.equal encoded.Length 9 "frame header is always 9 bytes"
      let decoded = parseFrameHeader encoded
      Expect.equal decoded original "encode >> decode == id"

    testCase "encode clears the reserved bit on the stream identifier" <| fun _ ->
      // The stream identifier field is 31 bits; the top bit of byte 5 must be 0.
      let h = { length = 0; ``type`` = 0uy; flags = 0uy; streamIdentifier = Int32.MaxValue }
      let encoded = encodeFrameHeader h
      Expect.equal (encoded.[5] &&& 0x80uy) 0uy "reserved bit must be cleared"
      let decoded = parseFrameHeader encoded
      Expect.equal decoded.streamIdentifier Int32.MaxValue "round-trips max 31-bit value"

    testCase "decode reads 24-bit length in network order" <| fun _ ->
      // Maximum payload length per default SETTINGS is 16384, but the field
      // itself is 24 bits (up to 0xFFFFFF). Test the high byte is honoured.
      let h = { length = 0x010203; ``type`` = 0uy; flags = 0uy; streamIdentifier = 1 }
      let encoded = encodeFrameHeader h
      Expect.equal encoded.[0] 0x01uy "high byte of length"
      Expect.equal encoded.[1] 0x02uy "mid byte of length"
      Expect.equal encoded.[2] 0x03uy "low byte of length"
      Expect.equal (parseFrameHeader encoded).length 0x010203 "decoded length"
  ]

let private encodeFrameToBytes (encInfo: EncodeInfo) (payload: FramePayload) =
  let header, chunks = encodeFramePayload encInfo payload
  // Total emitted payload bytes
  let payloadBytes = chunks |> List.sumBy (fun a -> a.Length)
  Expect.equal payloadBytes header.length "encoded length field matches actual payload size"
  let bytes =
    [|
      yield! encodeFrameHeader header
      for c in chunks do yield! c
    |]
  bytes

/// Run an encode -> wire-bytes -> decode round-trip through the on-the-wire
/// frame format and assert the payload matches.
let private roundTrip (encInfo: EncodeInfo) (payload: FramePayload) =
  let bytes = encodeFrameToBytes encInfo payload
  let header = parseFrameHeader (Array.sub bytes 0 9)
  let payloadBytes = Array.sub bytes 9 header.length
  let decoded = payloadDecoders.[int header.``type``] header payloadBytes
  header, decoded

[<Tests>]
let framePayloadTests (_ : SuaveConfig) =
  let encInfo flags sid = { flags = flags; streamIdentifier = sid; padding = None }

  testList "Http2 frame payload" [
    testCase "DATA round-trip" <| fun _ ->
      let bytes = [| 1uy; 2uy; 3uy; 4uy; 5uy |]
      let h, p = roundTrip (encInfo 0x1uy 7) (Data(bytes, true))
      Expect.equal h.``type`` 0uy "DATA frame type"
      match p with
      | Data (b, endStream) ->
        Expect.sequenceEqual b bytes "data bytes preserved"
        Expect.isTrue endStream "END_STREAM flag preserved"
      | _ -> failtest "expected Data"

    testCase "HEADERS round-trip (no priority)" <| fun _ ->
      let bytes = [| 10uy; 20uy; 30uy |]
      let h, p = roundTrip (encInfo 0uy 5) (Headers(None, bytes))
      Expect.equal h.``type`` 1uy "HEADERS frame type"
      match p with
      | Headers (None, b) -> Expect.sequenceEqual b bytes "header block bytes preserved"
      | _ -> failtest "expected Headers None"

    testCase "HEADERS round-trip with priority preserves header block offset" <| fun _ ->
      // Regression: parseHeaders previously copied the header block fragment
      // from offset 0 of the priority-bearing payload, including the 5-byte
      // stream-dependency + weight prefix into the header block.
      let prio = { exclusive = false; streamIdentifier = 42; weight = 7uy }
      let bytes = [| 100uy; 101uy; 102uy; 103uy |]
      // 0x20 = PRIORITY flag on a HEADERS frame
      let h, p = roundTrip (encInfo 0x20uy 3) (Headers(Some prio, bytes))
      Expect.equal h.``type`` 1uy "HEADERS frame type"
      match p with
      | Headers (Some prio', b) ->
        Expect.equal prio'.streamIdentifier 42 "priority stream id preserved"
        Expect.equal prio'.weight 7uy "priority weight preserved"
        Expect.sequenceEqual b bytes "header block fragment preserved (no prefix bleed)"
      | _ -> failtest "expected Headers Some"

    testCase "PRIORITY frame is parsed without relying on the HEADERS PRIORITY flag" <| fun _ ->
      // Regression: parsePriority used to use the HEADERS-only PRIORITY flag
      // (0x20), causing standalone PRIORITY frames to decode as Priority None.
      let prio = { exclusive = true; streamIdentifier = 9; weight = 200uy }
      let h, p = roundTrip (encInfo 0uy 11) (Priority(Some prio))
      Expect.equal h.``type`` 2uy "PRIORITY frame type"
      match p with
      | Priority (Some prio') ->
        Expect.equal prio'.streamIdentifier 9 "stream id preserved"
        Expect.equal prio'.weight 200uy "weight preserved"
        Expect.isTrue prio'.exclusive "exclusive bit preserved"
      | _ -> failtest "expected Priority Some"

    testCase "SETTINGS encode only emits explicitly-set entries" <| fun _ ->
      // Regression: the previous encoder unconditionally emitted 36 bytes
      // (6 × 6-byte slots) even when settings were None, producing invalid
      // identifier-0 entries.
      let settings = { defaultSetting with maxConcurrentStreams = Some 100 }
      let h, _ = roundTrip (encInfo 0uy 0) (Settings(false, settings))
      Expect.equal h.length 6 "single explicit setting => 6 bytes payload"

    testCase "SETTINGS round-trips a non-default initial window size" <| fun _ ->
      let settings = { defaultSetting with initialWindowSize = 1048576 }
      let _, p = roundTrip (encInfo 0uy 0) (Settings(false, settings))
      match p with
      | Settings (_, s) ->
        Expect.equal s.initialWindowSize 1048576 "initial window size preserved"
      | _ -> failtest "expected Settings"

    testCase "SETTINGS round-trips multiple values" <| fun _ ->
      let settings =
        { defaultSetting with
            headerTableSize = 8192
            maxConcurrentStreams = Some 256
            maxFrameSize = 32768 }
      let _, p = roundTrip (encInfo 0uy 0) (Settings(false, settings))
      match p with
      | Settings (_, s) ->
        Expect.equal s.headerTableSize 8192 "header table size"
        Expect.equal s.maxConcurrentStreams (Some 256) "max concurrent streams"
        Expect.equal s.maxFrameSize 32768 "max frame size"
      | _ -> failtest "expected Settings"

    testCase "SETTINGS default is the RFC-7540 default for INITIAL_WINDOW_SIZE" <| fun _ ->
      // RFC 7540 §6.5.2: the initial value of SETTINGS_INITIAL_WINDOW_SIZE is
      // 65,535. The previous code had 4096 which would have caused immediate
      // flow-control mismatches with conforming peers.
      Expect.equal defaultSetting.initialWindowSize 65535 "RFC 7540 default"

    testCase "SETTINGS parser ignores unknown identifiers (RFC 7540 §6.5.2)" <| fun _ ->
      // Hand-craft a SETTINGS payload with an unknown identifier 0x00FF.
      let payload =
        [| 0x00uy; 0xFFuy; 0x00uy; 0x00uy; 0x00uy; 0x2auy |] // unknown id, value 42
      let h = { length = 6; ``type`` = 4uy; flags = 0uy; streamIdentifier = 0 }
      let p = parseSettings h payload
      match p with
      | Settings (false, s) ->
        Expect.equal s defaultSetting "unknown id leaves settings untouched"
      | _ -> failtest "expected Settings"

    testCase "SETTINGS parser rejects non-multiple-of-6 length" <| fun _ ->
      let payload = [| 0uy; 1uy; 0uy; 0uy; 0uy |]
      let h = { length = payload.Length; ``type`` = 4uy; flags = 0uy; streamIdentifier = 0 }
      Expect.throws (fun () -> parseSettings h payload |> ignore)
                    "must reject malformed SETTINGS"

    testCase "RST_STREAM round-trip" <| fun _ ->
      let _, p = roundTrip (encInfo 0uy 1) (RstStream ErrorCode.RefusedStream)
      match p with
      | RstStream code -> Expect.equal code ErrorCode.RefusedStream "error code"
      | _ -> failtest "expected RstStream"

    testCase "WINDOW_UPDATE round-trip" <| fun _ ->
      let _, p = roundTrip (encInfo 0uy 0) (WindowUpdate 65536)
      match p with
      | WindowUpdate n -> Expect.equal n 65536 "window increment"
      | _ -> failtest "expected WindowUpdate"

    testCase "PING round-trip" <| fun _ ->
      let opaque = [| 1uy; 2uy; 3uy; 4uy; 5uy; 6uy; 7uy; 8uy |]
      let _, p = roundTrip (encInfo 0x1uy 0) (Ping(true, opaque))
      match p with
      | Ping (ack, b) ->
        Expect.isTrue ack "ack flag preserved"
        Expect.sequenceEqual b opaque "opaque bytes preserved"
      | _ -> failtest "expected Ping"

    testCase "GOAWAY round-trip" <| fun _ ->
      let debug = [| 9uy; 9uy |]
      let _, p = roundTrip (encInfo 0uy 0) (GoAway(7, ErrorCode.ProtocolError, debug))
      match p with
      | GoAway (lastStream, code, dbg) ->
        Expect.equal lastStream 7 "last stream id"
        Expect.equal code ErrorCode.ProtocolError "error code"
        Expect.sequenceEqual dbg debug "debug data"
      | _ -> failtest "expected GoAway"

    testCase "CONTINUATION frame parses with type 9" <| fun _ ->
      // Regression: parseContinuation previously asserted type=8 which is
      // WINDOW_UPDATE, not CONTINUATION (=9).
      let bytes = [| 1uy; 2uy; 3uy |]
      let _, p = roundTrip (encInfo 0uy 1) (Continuation bytes)
      match p with
      | Continuation b -> Expect.sequenceEqual b bytes "continuation bytes preserved"
      | _ -> failtest "expected Continuation"

    testCase "ErrorCode round-trip" <| fun _ ->
      let codes =
        [ NoError; ProtocolError; InternalError; FlowControlError; SettingsTimeout
          StreamClosed; FrameSizeError; RefusedStream; Cancel; CompressionError
          ConnectError; EnhanceYourCalm; InadequateSecurity; HTTP11Required ]
      for c in codes do
        let n = fromErrorCode c
        Expect.equal (toErrorCode n) c (sprintf "round-trip for %A" c)
  ]

[<Tests>]
let hpackTests (_ : SuaveConfig) =
  testList "HPACK" [
    yield testCase "integer decode" <| fun _ ->
      Expect.equal (Hpack.decode 8 42uy (new MemoryStream([||]))) 42 "single-byte value"
      Expect.equal (Hpack.decode 5 31uy (new MemoryStream([| 154uy; 10uy |]))) 1337 "multi-byte value 1337"
      Expect.equal (Hpack.decode 5 10uy (new MemoryStream([||]))) 10 "fits in prefix"

    yield testCase "literal header field encode produces non-empty output" <| fun _ ->
      // Note: a full HPACK encoder<->decoder round-trip for literal headers is
      // covered as part of step 2 (HPACK + per-stream state machine). The
      // dynamic-table insertion path on the decode side currently mishandles
      // the empty-name literal form. For step 1 we only verify the encoder
      // emits some output here.
      let enc = newDynamicTableForEncoding 4096
      let bytes = Hpack.encodeHeader' defaultEncodeStrategy 4096 enc (toTokenHeaderList [ "custom-key", "custom-header" ])
      Expect.isGreaterThan bytes.Length 0 "encoder produced bytes"

    // The following four tests exercise the encoder/decoder round-trip for
    // each of the three encoding strategies (Naive, Static, Linear), and for
    // both Huffman-encoded and literal string forms. They guard against the
    // historical regressions where:
    //   * `encodeString` mis-computed the length-prefix width and produced
    //     garbage output in the Huffman path (Naive),
    //   * `lookupStaticRevIndex` had an empty body so Static/Linear emitted
    //     nothing when a header's name was in the static table,
    //   * `encodeTokenHeader` ignored `strategy.useHuffman` and always picked
    //     the Huffman path regardless of caller preference.
    let roundTrip strategy headers =
      let enc = newDynamicTableForEncoding 4096
      let bytes = Hpack.encodeHeader strategy 4096 enc headers
      Expect.isGreaterThan bytes.Length 0 "encoder produced bytes"
      let dec = newDynamicTableForDecoding 4096 4096
      Hpack.decodeHeader dec bytes

    yield testCase "Naive strategy round-trips a literal-name header" <| fun _ ->
      let strategy = { algorithm = Naive; useHuffman = false }
      let decoded = roundTrip strategy [ "custom-key", "custom-header" ]
      Expect.equal decoded [ "custom-key", "custom-header" ] "Naive (literal) round-trips"

    yield testCase "Naive strategy round-trips a Huffman-encoded header" <| fun _ ->
      let strategy = { algorithm = Naive; useHuffman = true }
      // "www.example.com" is the canonical Huffman example from RFC 7541
      // Appendix C.4.1 — its Huffman form (12 bytes) is shorter than the
      // literal form (15 bytes), so the encoder must select the H-bit branch.
      let decoded = roundTrip strategy [ "custom-key", "www.example.com" ]
      Expect.equal decoded [ "custom-key", "www.example.com" ] "Naive (Huffman) round-trips"

    yield testCase "Static strategy round-trips a static-table header" <| fun _ ->
      let strategy = { algorithm = Static; useHuffman = false }
      // ":path" is entry 4 (":path: /") and entry 5 (":path: /index.html") in
      // the static table — sending "/foo" forces the "literal with indexed
      // name" branch in `lookupStaticRevIndex`, exercising the formerly-empty
      // function body.
      let decoded = roundTrip strategy [ ":path", "/foo" ]
      Expect.equal decoded [ ":path", "/foo" ] "Static (indexed name) round-trips"

    yield testCase "Linear strategy round-trips a fully-indexed static header" <| fun _ ->
      let strategy = { algorithm = Linear; useHuffman = false }
      // ":method: GET" is entry 2 in the static table — it must be emitted as
      // a single "indexed" byte (0x82). Previously Linear produced an empty
      // block for this header.
      let decoded = roundTrip strategy [ ":method", "GET" ]
      Expect.equal decoded [ ":method", "GET" ] "Linear (fully indexed) round-trips"

    yield testCase "decode literal header field with incremental indexing, new name (RFC 7541 C.2.1)" <| fun _ ->
      // Regression for the "Empty header value" bug on literal-name decode:
      // extractByteString used to read from offset 0 of the underlying
      // MemoryStream buffer and never advanced Position, so the second
      // headerStuff call inside insertNewName ended up consuming the very
      // first bytes of the input as the value-length prefix, decoding the
      // header value as empty.
      //
      // RFC 7541, Appendix C.2.1 hex dump:
      //   400a 6375 7374 6f6d 2d6b 6579 0d63 7573
      //   746f 6d2d 6865 6164 6572
      let bytes =
        [| 0x40uy; 0x0auy
           0x63uy; 0x75uy; 0x73uy; 0x74uy; 0x6fuy; 0x6duy; 0x2duy; 0x6buy; 0x65uy; 0x79uy
           0x0duy
           0x63uy; 0x75uy; 0x73uy; 0x74uy; 0x6fuy; 0x6duy; 0x2duy; 0x68uy; 0x65uy; 0x61uy; 0x64uy; 0x65uy; 0x72uy |]
      let dec = newDynamicTableForDecoding 4096 4096
      let decoded = Hpack.decodeHeader dec bytes
      Expect.equal decoded [ "custom-key", "custom-header" ] "decoded literal new-name header round-trip"

    yield testCase "decode accepts two consecutive dynamic table size updates (RFC 7541 §4.2)" <| fun _ ->
      // h2spec generic/5/15 — the encoder MAY emit up to two dynamic table
      // size updates at the start of a header block (e.g. to acknowledge a
      // reduction and then settle on a new value). The decoder must accept
      // both, including the case where the second update restores the size to
      // the advertised maximum. Previously `isSuitableSize` used a strict `<`
      // so size==maximum was rejected and the second 0x20-prefixed octet tore
      // down the connection.
      //
      // Wire format:
      //   0x20            — table size update, size = 0  (mask5 = 0)
      //   0x3F 0xE1 0x1F  — table size update, size = 4096 (5-bit prefix
      //                     value 31 + 4065 = 31 + 0x61 + (0x1F << 7))
      //   0x82            — indexed header field, static index 2 (":method: GET")
      let bytes = [| 0x20uy; 0x3Fuy; 0xE1uy; 0x1Fuy; 0x82uy |]
      let dec = newDynamicTableForDecoding 4096 4096
      let decoded = Hpack.decodeHeader dec bytes
      Expect.equal decoded [ ":method", "GET" ] "two size updates followed by a header decode"

    yield testCase "decode rejects an indexed header with an out-of-range index (RFC 7541 §2.3.3)" <| fun _ ->
      // h2spec hpack/2.3.3/1 — the index address space is the union of the
      // static and dynamic tables. A reference beyond the populated portion
      // (e.g. into the empty dynamic table) MUST surface as a decoding error
      // that the dispatch loop translates into a connection-level
      // GOAWAY(COMPRESSION_ERROR). Previously the dynamic branch was
      // unbounded and silently returned a stale circular-buffer entry, so the
      // request was served instead of the connection being torn down.
      //
      // 0xBE = 0x80 | 62 — indexed header, idx = 62 (one past the static
      // table, into a brand-new empty dynamic table).
      let bytes = [| 0xBEuy |]
      let dec = newDynamicTableForDecoding 4096 4096
      Expect.throws (fun () -> Hpack.decodeHeader dec bytes |> ignore)
                    "out-of-range indexed reference must raise a decoding error"

      // Index 0 (0x80) is reserved and must also be rejected even in Release
      // builds where the `assert` in `indexed` is compiled out.
      let dec2 = newDynamicTableForDecoding 4096 4096
      Expect.throws (fun () -> Hpack.decodeHeader dec2 [| 0x80uy |] |> ignore)
                    "indexed reference with index 0 must raise a decoding error"

    yield testCase "decode rejects literal header name with uppercase ASCII (RFC 7540 §8.1.2)" <| fun _ ->
      // h2spec http2/8.1.2/1: header field names with uppercase letters
      // MUST be treated as malformed. The HPACK decoder used to lower-case
      // the wire name before storing it, so the uppercase characters were
      // not observable to the HTTP/2 validation layer (extractRequestPseudoHeaders).
      // The decoder now raises `HpackHeaderNameUppercaseException` for any
      // literal-name path; indexed names (static/dynamic table) cannot carry
      // uppercase by construction.
      //
      // Wire format: 0x40 (literal with incremental indexing, new name),
      // 0x06 'X','-','T','e','s','t' (uppercase name), 0x01 '1' (value).
      let bytes =
        [| 0x40uy
           0x06uy; byte 'X'; byte '-'; byte 'T'; byte 'e'; byte 's'; byte 't'
           0x01uy; byte '1' |]
      let dec = newDynamicTableForDecoding 4096 4096
      let threwUpper =
        try
          Hpack.decodeHeader dec bytes |> ignore
          false
        with
        | Hpack.HpackHeaderNameUppercaseException _ -> true
        | _ -> false
      Expect.isTrue threwUpper
        "literal header name with uppercase ASCII must raise HpackHeaderNameUppercaseException"

    yield testCase "decode accepts an all-lowercase literal header name" <| fun _ ->
      // Companion to the uppercase test above: same wire layout but with a
      // lowercase name should decode normally and round-trip the value.
      let bytes =
        [| 0x40uy
           0x06uy; byte 'x'; byte '-'; byte 't'; byte 'e'; byte 's'; byte 't'
           0x01uy; byte '1' |]
      let dec = newDynamicTableForDecoding 4096 4096
      let decoded = Hpack.decodeHeader dec bytes
      Expect.equal decoded [ "x-test", "1" ] "lowercase literal name decodes intact"

    yield testCase "decodeHeaderBounded enforces the decoded list-size cap (HPACK bomb defence)" <| fun _ ->
      // Defence against the "HTTP/2 bomb" amplification attack
      // (https://blog.calif.io/p/codex-discovered-a-hidden-http2-bomb):
      // a small wire payload can expand to a huge decoded header list via
      // repeated indexed-header references. We populate the dynamic table
      // with one entry whose value alone exceeds the budget and then send
      // a single indexed reference to it (1 byte); the bounded decoder
      // must abort with HpackHeaderListTooLargeException instead of
      // returning the giant header.
      //
      // Wire format:
      //   1) literal header w/ incremental indexing, new name (0x40)
      //        name  = "x"   (length 1)
      //        value = 200 × 'a' as a non-Huffman string (length-prefix 0x7F+73 = 0x7F,0x49)
      //      -> dynamic table entry 62: ("x", 200×'a')
      //   2) indexed reference 0xBE (= 0x80 | 62) — replays that entry.
      let value = Array.create 200 (byte 'a')
      let lit =
        [| yield 0x40uy            // literal, incremental indexing, new name
           yield 0x01uy             // name length = 1
           yield byte 'x'
           // value length 200 = 127 + 73 → 0x7F, 0x49
           yield 0x7Fuy
           yield 0x49uy
           yield! value |]
      let bytes = Array.append lit [| 0xBEuy |]
      let dec = newDynamicTableForDecoding 4096 4096
      // Cap is set well below 200 + name + 32 to force the trip.
      Expect.throwsT<HpackHeaderListTooLargeException>
        (fun () -> Hpack.decodeHeaderBounded dec (Some 64) bytes |> ignore)
        "indexed reference into oversized dynamic-table entry must trip the bounded decoder"

      // Sanity: with a comfortable cap, the same input decodes normally.
      let dec2 = newDynamicTableForDecoding 4096 4096
      let decoded = Hpack.decodeHeaderBounded dec2 (Some 4096) bytes
      Expect.equal decoded.Length 2 "two headers decoded under a generous cap"

      // Sanity: passing `None` is equivalent to the legacy decoder.
      let dec3 = newDynamicTableForDecoding 4096 4096
      let decoded' = Hpack.decodeHeaderBounded dec3 None bytes
      Expect.equal decoded'.Length 2 "None cap matches legacy unbounded behaviour"
  ]

[<Tests>]
let huffmanTests (_ : SuaveConfig) =
  testList "HPACK Huffman" [
    testCase "encode/decode round-trip on ASCII string" <| fun _ ->
      let buf1 = Array.zeroCreate<byte> 4096
      let buf2 = Array.zeroCreate<byte> 4096
      let decoder = Decoding.decode buf1 4096
      let encoder = Encoding.encode buf2
      let original = "Hello, HTTP/2 + HPACK!"
      let arr = System.Text.Encoding.UTF8.GetBytes original
      let encoded = encoder (new MemoryStream(arr, false))
      let decodedBytes = decoder (new MemoryStream(encoded, false)) encoded.Length
      Expect.equal (System.Text.Encoding.UTF8.GetString decodedBytes) original "huffman round-trip"
  ]

// ---------------------------------------------------------------------------
// Step 2 — stream state machine, CONTINUATION reassembly, flow control.
// These pieces are pure data-structure tests; they exercise the new HTTP/2
// scaffolding before it gets wired into the connection lifecycle.
// ---------------------------------------------------------------------------

[<Tests>]
let streamStateTests (_ : SuaveConfig) =
  let ok = function
    | Ok s -> s
    | Result.Error e -> failtestf "expected Ok, got Error %A" e
  let err = function
    | Result.Error e -> e
    | Ok s -> failtestf "expected Error, got Ok %A" s

  testList "Http2 stream state machine" [
    testCase "Idle + RecvHeaders endStream=false -> Open" <| fun _ ->
      Expect.equal (ok (transitionStream Idle (RecvHeaders false))) Open "Open"

    testCase "Idle + RecvHeaders endStream=true -> HalfClosedRemote" <| fun _ ->
      Expect.equal (ok (transitionStream Idle (RecvHeaders true))) HalfClosedRemote "HalfClosedRemote"

    testCase "Idle + SendHeaders endStream=true -> HalfClosedLocal" <| fun _ ->
      Expect.equal (ok (transitionStream Idle (SendHeaders true))) HalfClosedLocal "HalfClosedLocal"

    testCase "Idle + RecvData is a PROTOCOL_ERROR" <| fun _ ->
      Expect.equal (err (transitionStream Idle (RecvData false))) ProtocolError "PROTOCOL_ERROR"

    testCase "Idle + RST_STREAM is a PROTOCOL_ERROR (RFC 7540 §6.4)" <| fun _ ->
      // RST_STREAM on an idle stream is illegal; the catch-all 'RST always closes'
      // rule must not swallow this case.
      Expect.equal (err (transitionStream Idle RecvRstStream)) ProtocolError "PROTOCOL_ERROR"

    testCase "Idle + SendPushPromise -> ReservedLocal" <| fun _ ->
      Expect.equal (ok (transitionStream Idle SendPushPromise)) ReservedLocal "ReservedLocal"

    testCase "ReservedLocal + SendHeaders -> HalfClosedRemote" <| fun _ ->
      // We promised a push; once we send the headers the peer can't send anything
      // back on this stream.
      Expect.equal (ok (transitionStream ReservedLocal (SendHeaders false))) HalfClosedRemote "HalfClosedRemote"

    testCase "Open + RecvData endStream=false stays Open" <| fun _ ->
      Expect.equal (ok (transitionStream Open (RecvData false))) Open "Open"

    testCase "Open + RecvData endStream=true -> HalfClosedRemote" <| fun _ ->
      Expect.equal (ok (transitionStream Open (RecvData true))) HalfClosedRemote "HalfClosedRemote"

    testCase "Open + SendData endStream=true -> HalfClosedLocal" <| fun _ ->
      Expect.equal (ok (transitionStream Open (SendData true))) HalfClosedLocal "HalfClosedLocal"

    testCase "Open + RecvRstStream -> Closed" <| fun _ ->
      Expect.equal (ok (transitionStream Open RecvRstStream)) Closed "Closed"

    testCase "HalfClosedRemote + SendData endStream=true -> Closed" <| fun _ ->
      Expect.equal (ok (transitionStream HalfClosedRemote (SendData true))) Closed "Closed"

    testCase "HalfClosedRemote + RecvData is STREAM_CLOSED" <| fun _ ->
      // Peer already announced END_STREAM; sending more is illegal.
      Expect.equal (err (transitionStream HalfClosedRemote (RecvData false))) StreamClosed "STREAM_CLOSED"

    testCase "HalfClosedLocal + RecvData endStream=true -> Closed" <| fun _ ->
      Expect.equal (ok (transitionStream HalfClosedLocal (RecvData true))) Closed "Closed"

    testCase "HalfClosedLocal + SendData is STREAM_CLOSED" <| fun _ ->
      // We've already sent END_STREAM; sending more is a local bug.
      Expect.equal (err (transitionStream HalfClosedLocal (SendData false))) StreamClosed "STREAM_CLOSED"

    testCase "Closed + RecvData is STREAM_CLOSED" <| fun _ ->
      Expect.equal (err (transitionStream Closed (RecvData false))) StreamClosed "STREAM_CLOSED"

    testCase "Closed + RecvRstStream is allowed and stays Closed" <| fun _ ->
      // RST_STREAM is idempotent in Closed (within the brief window the peer
      // may still be in flight); accepting it is harmless.
      Expect.equal (ok (transitionStream Closed RecvRstStream)) Closed "Closed"
  ]

[<Tests>]
let headerBlockReassemblyTests (_ : SuaveConfig) =
  let hdrFlags (endHeaders: bool) (endStream: bool) =
    let mutable f = 0uy
    if endHeaders then f <- f ||| 0x4uy
    if endStream then f <- f ||| 0x1uy
    f
  let mkHeaders (endHeaders: bool) (endStream: bool) streamId =
    { length = 0; ``type`` = 1uy; flags = hdrFlags endHeaders endStream; streamIdentifier = streamId }
  let mkContinuation (endHeaders: bool) streamId =
    let f = if endHeaders then 0x4uy else 0uy
    { length = 0; ``type`` = 9uy; flags = f; streamIdentifier = streamId }

  testList "Http2 HEADERS/CONTINUATION reassembly" [
    testCase "single HEADERS with END_HEADERS completes immediately" <| fun _ ->
      let h = mkHeaders true false 3
      let fragment = [| 1uy; 2uy; 3uy |]
      match startHeaderBlock h fragment false false with
      | Complete (sid, push, frag, es) ->
        Expect.equal sid 3 "stream id"
        Expect.isFalse push "not push promise"
        Expect.sequenceEqual frag fragment "fragment preserved"
        Expect.isFalse es "end_stream preserved"
      | other -> failtestf "expected Complete, got %A" other

    testCase "HEADERS without END_HEADERS asks for more" <| fun _ ->
      let h = mkHeaders false false 5
      match startHeaderBlock h [| 0xaauy |] false false with
      | NeedMore acc ->
        Expect.equal acc.streamId 5 "stream id"
        Expect.equal acc.pending.Length 1 "buffered 1 byte"
      | other -> failtestf "expected NeedMore, got %A" other

    testCase "CONTINUATION on the same stream concatenates and completes" <| fun _ ->
      let h1 = mkHeaders false true 7
      let acc =
        match startHeaderBlock h1 [| 1uy; 2uy |] false true with
        | NeedMore a -> a
        | other -> failtestf "expected NeedMore, got %A" other
      let h2 = mkContinuation true 7
      match feedContinuation acc h2 [| 3uy; 4uy; 5uy |] with
      | Complete (sid, _, frag, es) ->
        Expect.equal sid 7 "stream id"
        Expect.sequenceEqual frag [| 1uy; 2uy; 3uy; 4uy; 5uy |] "fragments concatenated"
        Expect.isTrue es "end_stream propagates from the originating HEADERS"
      | other -> failtestf "expected Complete, got %A" other

    testCase "interleaved non-CONTINUATION frame is a PROTOCOL_ERROR" <| fun _ ->
      let h1 = mkHeaders false false 9
      let acc =
        match startHeaderBlock h1 [| 1uy |] false false with
        | NeedMore a -> a
        | other -> failtestf "expected NeedMore, got %A" other
      let dataFrame = { length = 0; ``type`` = 0uy; flags = 0uy; streamIdentifier = 9 }
      match feedContinuation acc dataFrame [||] with
      | ReassemblyAbort ProtocolError -> ()
      | other -> failtestf "expected ReassemblyAbort ProtocolError, got %A" other

    testCase "CONTINUATION on a different stream is a PROTOCOL_ERROR" <| fun _ ->
      let h1 = mkHeaders false false 11
      let acc =
        match startHeaderBlock h1 [| 1uy |] false false with
        | NeedMore a -> a
        | other -> failtestf "expected NeedMore, got %A" other
      let cont = mkContinuation true 13 // wrong stream
      match feedContinuation acc cont [| 2uy |] with
      | ReassemblyAbort ProtocolError -> ()
      | other -> failtestf "expected ReassemblyAbort ProtocolError, got %A" other

    testCase "multiple CONTINUATION frames concatenate in order" <| fun _ ->
      let h1 = mkHeaders false false 1
      let acc1 =
        match startHeaderBlock h1 [| 1uy |] false false with
        | NeedMore a -> a | _ -> failtest "need more"
      let acc2 =
        match feedContinuation acc1 (mkContinuation false 1) [| 2uy; 3uy |] with
        | NeedMore a -> a | _ -> failtest "need more"
      match feedContinuation acc2 (mkContinuation true 1) [| 4uy |] with
      | Complete (_, _, frag, _) ->
        Expect.sequenceEqual frag [| 1uy; 2uy; 3uy; 4uy |] "all fragments concatenated in order"
      | other -> failtestf "expected Complete, got %A" other

    testCase "PUSH_PROMISE origin is preserved through CONTINUATION" <| fun _ ->
      let h = mkHeaders false false 2
      let acc =
        match startHeaderBlock h [| 9uy |] true false with
        | NeedMore a -> a | _ -> failtest "need more"
      Expect.isTrue acc.isPushPromise "starts as push promise"
      match feedContinuation acc (mkContinuation true 2) [||] with
      | Complete (_, isPush, _, _) -> Expect.isTrue isPush "stays push promise"
      | other -> failtestf "expected Complete, got %A" other
  ]

[<Tests>]
let flowControlTests (_ : SuaveConfig) =
  testList "Http2 flow control" [
    testCase "newFlowControlWindow uses the configured initial value" <| fun _ ->
      let w = newFlowControlWindow 65535
      Expect.equal w.available 65535 "initial available"

    testCase "tryConsume succeeds and decrements" <| fun _ ->
      let w = newFlowControlWindow 100
      Expect.isTrue (tryConsume w 30) "consume 30 of 100"
      Expect.equal w.available 70 "available is 70"

    testCase "tryConsume of exactly the available amount succeeds and leaves 0" <| fun _ ->
      let w = newFlowControlWindow 50
      Expect.isTrue (tryConsume w 50) "consume 50 of 50"
      Expect.equal w.available 0 "available is 0"

    testCase "tryConsume larger than the window fails without mutating" <| fun _ ->
      let w = newFlowControlWindow 10
      Expect.isFalse (tryConsume w 11) "cannot consume 11 of 10"
      Expect.equal w.available 10 "window unchanged on failure"

    testCase "tryConsume of a negative value fails" <| fun _ ->
      let w = newFlowControlWindow 100
      Expect.isFalse (tryConsume w -5) "negative consume rejected"
      Expect.equal w.available 100 "window unchanged"

    testCase "increment adds and reports Ok" <| fun _ ->
      let w = newFlowControlWindow 0
      match increment w 1000 with
      | Ok () -> Expect.equal w.available 1000 "available now 1000"
      | Result.Error e -> failtestf "expected Ok, got %A" e

    testCase "increment of 0 is a PROTOCOL_ERROR (RFC 7540 §6.9.1)" <| fun _ ->
      let w = newFlowControlWindow 100
      match increment w 0 with
      | Result.Error ProtocolError -> Expect.equal w.available 100 "window unchanged"
      | other -> failtestf "expected ProtocolError, got %A" other

    testCase "increment with negative delta is a PROTOCOL_ERROR" <| fun _ ->
      let w = newFlowControlWindow 100
      match increment w -1 with
      | Result.Error ProtocolError -> Expect.equal w.available 100 "window unchanged"
      | other -> failtestf "expected ProtocolError, got %A" other

    testCase "increment that overflows the max is a FLOW_CONTROL_ERROR" <| fun _ ->
      // 2^31 - 1 is the max legal window per RFC 7540 §6.9.1.
      let w = newFlowControlWindow (maxFlowControlWindow - 100)
      match increment w 200 with
      | Result.Error FlowControlError -> Expect.equal w.available (maxFlowControlWindow - 100) "window unchanged on overflow"
      | other -> failtestf "expected FlowControlError, got %A" other

    testCase "applyInitialWindowSizeChange shifts the window by the signed delta" <| fun _ ->
      // RFC 7540 §6.9.2: SETTINGS_INITIAL_WINDOW_SIZE adjustments are signed.
      let w = newFlowControlWindow 100
      match applyInitialWindowSizeChange w 65535 70000 with
      | Ok () -> Expect.equal w.available (100 + (70000 - 65535)) "window shifted up"
      | Result.Error e -> failtestf "expected Ok, got %A" e

    testCase "applyInitialWindowSizeChange allows the window to go negative on shrink" <| fun _ ->
      // RFC 7540 §6.9.2: a negative window is legal and indicates the sender
      // must block until the next WINDOW_UPDATE.
      let w = newFlowControlWindow 10
      match applyInitialWindowSizeChange w 65535 5 with
      | Ok () -> Expect.equal w.available (10 + (5 - 65535)) "window went negative"
      | Result.Error e -> failtestf "expected Ok, got %A" e

    testCase "applyInitialWindowSizeChange that overflows is FLOW_CONTROL_ERROR" <| fun _ ->
      let w = newFlowControlWindow (maxFlowControlWindow - 5)
      match applyInitialWindowSizeChange w 0 1000 with
      | Result.Error FlowControlError -> ()
      | other -> failtestf "expected FlowControlError, got %A" other
  ]

// ---------------------------------------------------------------------------
// Step 5 — frame read/dispatch loop pure helpers.
//
// The dispatch loop itself is a stateful object on top of a transport and is
// exercised end-to-end via the H2SpecHost fixture. The pure helpers below
// (HPACK response encoding + request-header pseudo-header extraction) are
// unit-tested here to lock in their semantics.
// ---------------------------------------------------------------------------

[<Tests>]
let dispatchLoopHelperTests (_ : SuaveConfig) =
  testList "Http2 dispatch loop helpers" [

    testCase "encodeHpackHeaderBlock round-trips through the in-tree decoder" <| fun _ ->
      // The dispatch loop hands header lists to the full HPACK encoder in
      // `Suave.Hpack` via a per-connection encoder dynamic table. The output
      // must be parseable by a peer decoder; we round-trip it through the
      // in-tree decoder here to guard against future encoder regressions.
      let encTbl = newDynamicTableForEncoding 4096
      let encoded =
        Http2.encodeHpackHeaderBlock encTbl
          [ ":status", "200"
            "content-type", "text/plain"
            "content-length", "5" ]
      let dt = newDynamicTableForDecoding 4096 4096
      let decoded = Hpack.decodeHeader dt encoded
      Expect.equal decoded
        [ ":status", "200"
          "content-type", "text/plain"
          "content-length", "5" ]
        "HPACK header block round-trips"

    testCase "encodeHpackHeaderBlock preserves header order across calls on the same encoder table" <| fun _ ->
      // HPACK is stateful: a second call on the same encoder dynamic table may
      // emit indexed references to entries inserted by the first call. The
      // peer's decoder, sharing state, must still decode the same headers.
      let encTbl = newDynamicTableForEncoding 4096
      let decTbl = newDynamicTableForDecoding 4096 4096
      let first  = Http2.encodeHpackHeaderBlock encTbl [ ":status", "200"; "content-type", "text/plain" ]
      let second = Http2.encodeHpackHeaderBlock encTbl [ ":status", "200"; "content-type", "text/plain" ]
      Expect.equal (Hpack.decodeHeader decTbl first)
                   [ ":status", "200"; "content-type", "text/plain" ]
                   "first block decodes"
      Expect.equal (Hpack.decodeHeader decTbl second)
                   [ ":status", "200"; "content-type", "text/plain" ]
                   "second block decodes with shared dynamic-table state"

    testCase "encodeHpackHeaderBlock lowercases header names on the wire" <| fun _ ->
      // HTTP/2 (RFC 7540 §8.1.2) requires lowercase field names on the wire.
      // `Hpack.toToken` lowercases names before they reach the encoder.
      let encTbl = newDynamicTableForEncoding 4096
      let encoded = Http2.encodeHpackHeaderBlock encTbl [ "Content-Type", "text/plain" ]
      let decTbl = newDynamicTableForDecoding 4096 4096
      match Hpack.decodeHeader decTbl encoded with
      | [ name, _ ] -> Expect.equal name "content-type" "name was lowercased"
      | other -> failtestf "expected single header, got %A" other

    testCase "extractRequestPseudoHeaders splits pseudo and regular headers" <| fun _ ->
      let headers =
        [ ":method", "GET"
          ":scheme", "http"
          ":path", "/foo?q=1"
          ":authority", "example.com"
          "accept", "*/*" ]
      match Http2.extractRequestPseudoHeaders headers with
      | Ok (m, p, s, a, regular) ->
        Expect.equal m "GET"             ":method"
        Expect.equal p "/foo?q=1"        ":path"
        Expect.equal s "http"            ":scheme"
        Expect.equal a "example.com"     ":authority"
        Expect.equal regular [ "accept", "*/*" ] "regular headers"
      | Result.Error err -> failtestf "expected Ok, got %A" err

    testCase "extractRequestPseudoHeaders rejects a missing :method" <| fun _ ->
      let headers =
        [ ":scheme", "http"
          ":path", "/" ]
      match Http2.extractRequestPseudoHeaders headers with
      | Result.Error ProtocolError -> ()
      | other -> failtestf "expected ProtocolError, got %A" other

    testCase "extractRequestPseudoHeaders rejects pseudo-header after regular" <| fun _ ->
      // RFC 7540 §8.1.2.1: pseudo-header fields MUST appear before regular
      // header fields.
      let headers =
        [ ":method", "GET"
          "accept", "*/*"
          ":path", "/"
          ":scheme", "http" ]
      match Http2.extractRequestPseudoHeaders headers with
      | Result.Error ProtocolError -> ()
      | other -> failtestf "expected ProtocolError, got %A" other

    testCase "extractRequestPseudoHeaders rejects a duplicate :path" <| fun _ ->
      let headers =
        [ ":method", "GET"
          ":scheme", "http"
          ":path", "/a"
          ":path", "/b" ]
      match Http2.extractRequestPseudoHeaders headers with
      | Result.Error ProtocolError -> ()
      | other -> failtestf "expected ProtocolError, got %A" other

    testCase "extractRequestPseudoHeaders rejects connection-specific fields" <| fun _ ->
      // RFC 7540 §8.1.2.2: connection-specific header fields MUST be treated
      // as malformed.
      let headers =
        [ ":method", "GET"
          ":scheme", "http"
          ":path", "/"
          "connection", "close" ]
      match Http2.extractRequestPseudoHeaders headers with
      | Result.Error ProtocolError -> ()
      | other -> failtestf "expected ProtocolError, got %A" other

    testCase "extractRequestPseudoHeaders accepts TE: trailers only" <| fun _ ->
      // RFC 7540 §8.1.2.2: the TE header field MAY appear in an HTTP/2
      // request, but the only allowed value is "trailers".
      let headersOk =
        [ ":method", "GET"
          ":scheme", "http"
          ":path", "/"
          "te", "trailers" ]
      match Http2.extractRequestPseudoHeaders headersOk with
      | Ok _ -> ()
      | other -> failtestf "expected Ok, got %A" other

    testCase "extractRequestPseudoHeaders rejects TE with non-trailers value" <| fun _ ->
      let headers =
        [ ":method", "GET"
          ":scheme", "http"
          ":path", "/"
          "te", "gzip" ]
      match Http2.extractRequestPseudoHeaders headers with
      | Result.Error ProtocolError -> ()
      | other -> failtestf "expected ProtocolError, got %A" other

    testCase "extractRequestPseudoHeaders rejects uppercase header field names (RFC 7540 §8.1.2)" <| fun _ ->
      // h2spec http2/8.1.2/1: any uppercase ASCII in a header field name is
      // malformed and MUST be treated as a stream PROTOCOL_ERROR.
      let headers =
        [ ":method", "GET"
          ":scheme", "http"
          ":path", "/"
          "X-Test", "1" ]
      match Http2.extractRequestPseudoHeaders headers with
      | Result.Error ProtocolError -> ()
      | other -> failtestf "expected ProtocolError, got %A" other

    testCase "extractRequestPseudoHeaders rejects a single uppercase letter anywhere" <| fun _ ->
      let headers =
        [ ":method", "GET"
          ":scheme", "http"
          ":path", "/"
          "contenT-type", "text/plain" ]
      match Http2.extractRequestPseudoHeaders headers with
      | Result.Error ProtocolError -> ()
      | other -> failtestf "expected ProtocolError, got %A" other

    testCase "extractRequestPseudoHeaders rejects an empty :path (RFC 7540 §8.1.2.3)" <| fun _ ->
      // h2spec http2/8.1.2.3/1: ":path" MUST NOT be empty for HTTP/HTTPS.
      let headers =
        [ ":method", "GET"
          ":scheme", "http"
          ":path", "" ]
      match Http2.extractRequestPseudoHeaders headers with
      | Result.Error ProtocolError -> ()
      | other -> failtestf "expected ProtocolError, got %A" other

    testCase "newStreamData starts in Idle with configured windows" <| fun _ ->
      let s = Http2.newStreamData 12345 65535
      Expect.equal s.state StreamState.Idle "state Idle"
      Expect.equal s.outboundWindow.available 12345 "outbound = peer initial"
      Expect.equal s.inboundWindow.available 65535 "inbound = local initial"
      Expect.equal s.requestHeaders [] "no headers yet"
      Expect.equal s.trailers [] "no trailers yet"
      Expect.isFalse s.endStreamReceived "END_STREAM not yet seen"
      Expect.isFalse s.dispatched "not dispatched"
  ]

// ---------------------------------------------------------------------------
// Step 3 — h2c upgrade detection and HTTP2-Settings decoding (RFC 7540 §3.2).
// These tests only cover the pure pieces of the upgrade path; the actual
// connection handoff is exercised through the existing Web.fs integration
// tests (which still pass — non-h2c traffic is unaffected).
// ---------------------------------------------------------------------------

[<Tests>]
let h2cUpgradeTests (_ : SuaveConfig) =
  let mkRequest (headers: (string * string) list) =
    { HttpRequest.empty with
        headers = System.Collections.Generic.List<_>(headers) }

  // The minimal client SETTINGS payload is 0 bytes — RFC 7540 allows it.
  // base64url("") = ""
  let validUpgradeHeaders : (string * string) list =
    [ "Host", "example.com"
      "Connection", "Upgrade, HTTP2-Settings"
      "Upgrade", "h2c"
      "HTTP2-Settings", "" ]

  testList "Http2 h2c upgrade" [
    testCase "decodeBase64Url accepts standard base64" <| fun _ ->
      let bytes = H2cUpgrade.decodeBase64Url "AAQAAP__"
      Expect.isSome bytes "should decode"
      Expect.equal (Option.get bytes).Length 6 "6-byte SETTINGS entry"

    testCase "decodeBase64Url accepts unpadded input" <| fun _ ->
      // base64url has no padding; "AA" decodes to a single 0 byte once we
      // re-pad to "AA==".
      let bytes = H2cUpgrade.decodeBase64Url "AA"
      Expect.isSome bytes "should decode"
      Expect.equal (Option.get bytes) [| 0uy |] "single 0 byte"

    testCase "decodeBase64Url translates the URL-safe alphabet" <| fun _ ->
      // 0xFB 0xFF decodes from standard base64 "+/8=" and base64url "-_8".
      let std = H2cUpgrade.decodeBase64Url "+/8="
      let url = H2cUpgrade.decodeBase64Url "-_8"
      Expect.equal std url "url-safe and standard alphabets agree"

    testCase "decodeBase64Url returns None on garbage" <| fun _ ->
      Expect.isNone (H2cUpgrade.decodeBase64Url "!!!not base64!!!") "rejected"

    testCase "tryDecodeHttp2SettingsHeader accepts an empty payload" <| fun _ ->
      // RFC 7540 §3.2.1: an empty SETTINGS payload is legal — the client
      // accepts the server defaults.
      match H2cUpgrade.tryDecodeHttp2SettingsHeader "" with
      | Some s -> Expect.equal s defaultSetting "empty -> defaults"
      | None -> failtest "should accept empty payload"

    testCase "tryDecodeHttp2SettingsHeader decodes a single SETTINGS entry" <| fun _ ->
      // Encode SETTINGS_INITIAL_WINDOW_SIZE (id=4) = 0xFFFF as the on-wire
      // SETTINGS body, then base64url it (no padding).
      let payload = [| 0x00uy; 0x04uy; 0x00uy; 0x00uy; 0xFFuy; 0xFFuy |]
      let b64 = System.Convert.ToBase64String(payload).TrimEnd('=')
      match H2cUpgrade.tryDecodeHttp2SettingsHeader b64 with
      | Some s -> Expect.equal s.initialWindowSize 0xFFFF "initial window size decoded"
      | None -> failtest "should accept valid SETTINGS"

    testCase "tryDecodeHttp2SettingsHeader rejects non-multiple-of-6 length" <| fun _ ->
      // 5 bytes -> base64 -> tryDecode should reject.
      let bad = System.Convert.ToBase64String([| 1uy; 2uy; 3uy; 4uy; 5uy |]).TrimEnd('=')
      Expect.isNone (H2cUpgrade.tryDecodeHttp2SettingsHeader bad) "must reject"

    testCase "isH2cUpgradeRequest recognises a well-formed upgrade" <| fun _ ->
      Expect.isTrue
        (ConnectionFacade.isH2cUpgradeRequest (mkRequest validUpgradeHeaders))
        "all three signals present => h2c upgrade"

    testCase "isH2cUpgradeRequest is case-insensitive on token values" <| fun _ ->
      let req = mkRequest [
        "Host", "example.com"
        "Connection", "upgrade, http2-settings"
        "Upgrade", "H2C"
        "HTTP2-Settings", ""
      ]
      Expect.isTrue (ConnectionFacade.isH2cUpgradeRequest req)
                    "tokens are case-insensitive"

    testCase "isH2cUpgradeRequest rejects WebSocket upgrade" <| fun _ ->
      // Regression: WebSocket Upgrade flow must still go through the user web
      // part. The h2c classifier must not match it.
      let req = mkRequest [
        "Host", "example.com"
        "Connection", "Upgrade"
        "Upgrade", "websocket"
        "Sec-WebSocket-Key", "dGhlIHNhbXBsZSBub25jZQ=="
      ]
      Expect.isFalse (ConnectionFacade.isH2cUpgradeRequest req)
                     "websocket upgrade must not be intercepted as h2c"

    testCase "isH2cUpgradeRequest requires HTTP2-Settings header" <| fun _ ->
      let req = mkRequest [
        "Host", "example.com"
        "Connection", "Upgrade, HTTP2-Settings"
        "Upgrade", "h2c"
      ]
      Expect.isFalse (ConnectionFacade.isH2cUpgradeRequest req)
                     "missing HTTP2-Settings header"

    testCase "isH2cUpgradeRequest requires Connection header to mention HTTP2-Settings" <| fun _ ->
      let req = mkRequest [
        "Host", "example.com"
        "Connection", "Upgrade"
        "Upgrade", "h2c"
        "HTTP2-Settings", ""
      ]
      Expect.isFalse (ConnectionFacade.isH2cUpgradeRequest req)
                     "RFC 7540 §3.2 requires both 'Upgrade' and 'HTTP2-Settings' tokens"

    testCase "isH2cUpgradeRequest rejects a plain HTTP/1.1 GET" <| fun _ ->
      Expect.isFalse
        (ConnectionFacade.isH2cUpgradeRequest (mkRequest [ "Host", "example.com" ]))
        "no upgrade headers => regular request"

    testCase "register installs the upgrade handler hook" <| fun _ ->
      // The hook is registered eagerly by Tcp.createPools; calling register
      // again is idempotent and must leave a Some in place so any future
      // ConnectionFacade respects h2c upgrades.
      H2cUpgrade.register ()
      Expect.isTrue ConnectionFacade.Http2UpgradeHandler.IsSome
                    "Http2UpgradeHandler must be set"
  ]

// ---------------------------------------------------------------------------
// Step 3b — h2c prior-knowledge detection (RFC 7540 §3.4).
// A client with prior knowledge that the server speaks HTTP/2 cleartext
// opens the connection with the literal 24-byte preface
// ("PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n"). Detection is done by parsing the
// first line as if it were an HTTP/1.1 request line and matching the
// (method, target, version) triple — no other HTTP/1.1 request can look
// like this. These tests cover the pure detector plus the registration
// hook; the actual connection handoff is exercised end-to-end by the
// prior-knowledge integration test below.
// ---------------------------------------------------------------------------

[<Tests>]
let h2cPriorKnowledgeTests (_ : SuaveConfig) =
  testList "Http2 h2c prior-knowledge" [
    testCase "isHttp2PriorKnowledgePreface matches the canonical request line" <| fun _ ->
      Expect.isTrue
        (ConnectionFacade.isHttp2PriorKnowledgePreface "PRI" "*" "HTTP/2.0")
        "PRI * HTTP/2.0 is the HTTP/2 connection preface"

    testCase "isHttp2PriorKnowledgePreface rejects ordinary HTTP/1.1 GET" <| fun _ ->
      Expect.isFalse
        (ConnectionFacade.isHttp2PriorKnowledgePreface "GET" "/" "HTTP/1.1")
        "regular requests are not the preface"

    testCase "isHttp2PriorKnowledgePreface requires HTTP/2.0 version exactly" <| fun _ ->
      // OPTIONS * is legal in HTTP/1.1 but must not be mistaken for the preface.
      Expect.isFalse
        (ConnectionFacade.isHttp2PriorKnowledgePreface "OPTIONS" "*" "HTTP/1.1")
        "OPTIONS * HTTP/1.1 must remain HTTP/1.1"
      // The method must be the literal "PRI" — no other token can substitute.
      Expect.isFalse
        (ConnectionFacade.isHttp2PriorKnowledgePreface "GET" "*" "HTTP/2.0")
        "method must be PRI"
      // The path/target must be the literal "*".
      Expect.isFalse
        (ConnectionFacade.isHttp2PriorKnowledgePreface "PRI" "/" "HTTP/2.0")
        "target must be *"

    testCase "isHttp2PriorKnowledgePreface is case-sensitive on method" <| fun _ ->
      // RFC 7540 §3.5 specifies the preface bytes literally; lowercase "pri"
      // is not the connection preface and would also not match HTTP method
      // tokens (which are case-sensitive per RFC 9110).
      Expect.isFalse
        (ConnectionFacade.isHttp2PriorKnowledgePreface "pri" "*" "HTTP/2.0")
        "method comparison is byte-exact"

    testCase "register installs the prior-knowledge handler hook" <| fun _ ->
      // The hook is registered eagerly by Tcp.createPools; calling register
      // again is idempotent and must leave a Some in place.
      H2cPriorKnowledge.register ()
      Expect.isTrue ConnectionFacade.Http2PriorKnowledgeHandler.IsSome
                    "Http2PriorKnowledgeHandler must be set"
  ]

// ---------------------------------------------------------------------------
// Step 3c — h2c prior-knowledge end-to-end.
// Boots a real cleartext Suave server on a loopback port, sends the
// literal HTTP/2 connection preface over raw TCP, and confirms that the
// server responds with the HTTP/2 server preface (a SETTINGS frame). The
// test does not parse full HTTP/2 responses — it only verifies that the
// protocol switch happens (i.e. the server replies with HTTP/2 framing,
// not "HTTP/1.1 400 Bad Request").
// ---------------------------------------------------------------------------

[<Tests>]
let h2cPriorKnowledgeIntegrationTests (_ : SuaveConfig) =
  let getFreePort () =
    let l = new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    l.Start()
    let port = (l.LocalEndpoint :?> System.Net.IPEndPoint).Port
    l.Stop()
    port

  let withHttpServer (body: int -> unit) =
    let port = getFreePort ()
    let cts = new System.Threading.CancellationTokenSource()
    let cfg =
      { defaultConfig with
          bindings = [ HttpBinding.create HTTP System.Net.IPAddress.Loopback (uint16 port) ]
          cancellationToken = cts.Token }
    let ready, serverTask =
      Web.startWebServerAsync cfg (Suave.Successful.OK "h2c prior-knowledge")
    try
      ready |> Async.RunSynchronously |> ignore
      body port
    finally
      cts.Cancel()
      try serverTask.Wait(System.TimeSpan.FromSeconds 5.0) |> ignore with _ -> ()

  testList "Http2 h2c prior-knowledge integration" [
    testCase "server responds to the HTTP/2 preface with a SETTINGS frame" <| fun _ ->
      withHttpServer (fun port ->
        use client = new System.Net.Sockets.TcpClient()
        client.Connect(System.Net.IPAddress.Loopback, port)
        let stream = client.GetStream()
        // Send the literal 24-byte HTTP/2 connection preface, then an empty
        // SETTINGS frame (9-byte header, zero payload) so the server has a
        // complete frame to read after its own SETTINGS.
        let preface = System.Text.Encoding.ASCII.GetBytes connectionPreface
        let emptySettings : byte[] =
          [| 0uy; 0uy; 0uy   // length = 0
             4uy             // type = SETTINGS
             0uy             // flags = 0
             0uy; 0uy; 0uy; 0uy |] // stream id = 0
        stream.Write(preface, 0, preface.Length)
        stream.Write(emptySettings, 0, emptySettings.Length)
        stream.Flush()

        // Read the first 9 bytes of the server's response — that's a frame
        // header. RFC 7540 §3.5 mandates the server's first frame after the
        // preface be SETTINGS (type = 4). Anything else (in particular, a
        // textual "HTTP/1.1 400…" response) means the protocol switch failed.
        let buf : byte[] = Array.zeroCreate 9
        stream.ReadTimeout <- 5000
        let mutable offset = 0
        while offset < buf.Length do
          let n = stream.Read(buf, offset, buf.Length - offset)
          if n <= 0 then failtest "server closed before sending its SETTINGS frame"
          offset <- offset + n
        Expect.equal buf.[3] 4uy
          "server's first frame must be SETTINGS (type=4) per RFC 7540 §3.5"
        Expect.equal buf.[4] 0uy
          "server's initial SETTINGS frame must not have the ACK flag set"
        // The stream identifier of any SETTINGS frame is 0 (RFC 7540 §6.5).
        Expect.equal buf.[5] 0uy "stream id high byte = 0"
        Expect.equal buf.[6] 0uy "stream id mid-hi byte = 0"
        Expect.equal buf.[7] 0uy "stream id mid-lo byte = 0"
        Expect.equal buf.[8] 0uy "stream id low byte = 0")

    testCase "server emits GOAWAY(PROTOCOL_ERROR) on a malformed HTTP/2 preface" <| fun _ ->
      // h2spec http2/3.5/2 — when the 24-byte connection preface from the
      // client does not match the literal value mandated by RFC 7540 §3.5,
      // the server MUST treat it as a connection error of type
      // PROTOCOL_ERROR. h2spec accepts either an explicit GOAWAY frame or a
      // clean close; a bare TCP FIN with no data is reported as "unexpected
      // EOF". This test reproduces the malformed preface scenario and
      // asserts the server sends a GOAWAY frame on the wire before
      // closing.
      //
      // Note: we send the prior-knowledge form ("PRI * HTTP/2.0\r\n…") so
      // that the connection enters the `Http2Connection.startPriorKnowledge`
      // path. The first 16 bytes parse as an HTTP/1.1 request line; the
      // remaining 8 bytes are deliberately wrong ("XXXXXXXX") so the
      // preface compare fails.
      withHttpServer (fun port ->
        use client = new System.Net.Sockets.TcpClient()
        client.Connect(System.Net.IPAddress.Loopback, port)
        let stream = client.GetStream()
        let head = System.Text.Encoding.ASCII.GetBytes "PRI * HTTP/2.0\r\n"
        let badTail = System.Text.Encoding.ASCII.GetBytes "XXXXXXXX"
        stream.Write(head, 0, head.Length)
        stream.Write(badTail, 0, badTail.Length)
        stream.Flush()

        // We expect a GOAWAY frame (type = 7, stream id = 0, payload >= 8).
        // The server is allowed to send other connection-housekeeping
        // frames first (e.g. its own SETTINGS preface), so scan up to a
        // small fixed budget of frames. 4 is comfortably above what RFC
        // 7540 lets the server emit before the GOAWAY at this point: a
        // SETTINGS, an optional SETTINGS-ACK, and the GOAWAY itself.
        stream.ReadTimeout <- 5000
        let readExact n =
          let buf : byte[] = Array.zeroCreate n
          let mutable offset = 0
          let mutable closed = false
          while offset < n && not closed do
            let r =
              try stream.Read(buf, offset, n - offset)
              with _ -> 0
            if r <= 0 then closed <- true
            else offset <- offset + r
          if closed && offset < n then None else Some buf
        let mutable sawGoAway = false
        let mutable budget = 4
        while not sawGoAway && budget > 0 do
          budget <- budget - 1
          match readExact 9 with
          | None -> budget <- 0
          | Some hdrBytes ->
            let length =
              (int hdrBytes.[0] <<< 16)
              ||| (int hdrBytes.[1] <<< 8)
              ||| (int hdrBytes.[2])
            let ftype = hdrBytes.[3]
            let payload =
              if length > 0 then readExact length else Some [||]
            if ftype = 7uy then
              sawGoAway <- true
              match payload with
              | Some p ->
                Expect.isGreaterThanOrEqual p.Length 8
                  "GOAWAY payload must include last_stream_id and error_code"
                let errorCode =
                  ((uint32 p.[4]) <<< 24)
                  ||| ((uint32 p.[5]) <<< 16)
                  ||| ((uint32 p.[6]) <<< 8)
                  ||| (uint32 p.[7])
                // PROTOCOL_ERROR (RFC 7540 §7) is code 0x1.
                Expect.equal errorCode 1u
                  "GOAWAY error code on malformed preface must be PROTOCOL_ERROR"
              | None -> failtest "GOAWAY payload truncated"
            else
              ()
        Expect.isTrue sawGoAway
          "server must send GOAWAY(PROTOCOL_ERROR) before closing on a malformed preface")

    testCase "server emits GOAWAY(PROTOCOL_ERROR) on unknown frame in middle of header block" <| fun _ ->
      // h2spec http2/5.5/2 — RFC 7540 §6.10: once a HEADERS frame without
      // END_HEADERS has been sent, the only legal next frame on the
      // connection is a CONTINUATION on the same stream. Anything else —
      // including a frame type the server would normally discard as
      // unknown per §4.1/§5.5 — MUST be a connection error of type
      // PROTOCOL_ERROR. Previously the unknown-frame discard happened
      // unconditionally in the read loop and the server hung waiting for
      // the missing CONTINUATION until h2spec timed out.
      withHttpServer (fun port ->
        use client = new System.Net.Sockets.TcpClient()
        client.Connect(System.Net.IPAddress.Loopback, port)
        let stream = client.GetStream()
        let preface = System.Text.Encoding.ASCII.GetBytes connectionPreface
        let emptySettings : byte[] =
          [| 0uy; 0uy; 0uy; 4uy; 0uy; 0uy; 0uy; 0uy; 0uy |]
        stream.Write(preface, 0, preface.Length)
        stream.Write(emptySettings, 0, emptySettings.Length)

        // HEADERS frame on stream 1 with flags=0 (no END_HEADERS, no
        // END_STREAM). Single-byte payload 0x82 (indexed header field for
        // static index 2, ":method: GET") — enough to be a syntactically
        // well-formed header fragment.
        let headersFrame : byte[] =
          [| 0uy; 0uy; 1uy          // length = 1
             1uy                     // type = HEADERS
             0uy                     // flags = 0 (no END_HEADERS)
             0uy; 0uy; 0uy; 1uy      // stream id = 1
             0x82uy |]               // indexed header field
        stream.Write(headersFrame, 0, headersFrame.Length)

        // Now send an unknown extension frame type (0xFF) on the same
        // stream — illegal interleave per §6.10.
        let unknownFrame : byte[] =
          [| 0uy; 0uy; 0uy          // length = 0
             0xFFuy                  // type = unknown extension
             0uy                     // flags = 0
             0uy; 0uy; 0uy; 1uy |]   // stream id = 1
        stream.Write(unknownFrame, 0, unknownFrame.Length)
        stream.Flush()

        stream.ReadTimeout <- 5000
        let readExact n =
          let buf : byte[] = Array.zeroCreate n
          let mutable offset = 0
          let mutable closed = false
          while offset < n && not closed do
            let r =
              try stream.Read(buf, offset, n - offset)
              with _ -> 0
            if r <= 0 then closed <- true
            else offset <- offset + r
          if closed && offset < n then None else Some buf
        let mutable sawGoAway = false
        // Larger budget than the malformed-preface test: in addition to
        // the server's SETTINGS preface and optional SETTINGS-ACK, our
        // empty client SETTINGS triggers a SETTINGS-ACK from the server,
        // so we may receive several housekeeping frames before the
        // GOAWAY emitted in response to the unknown frame.
        let mutable budget = 8
        while not sawGoAway && budget > 0 do
          budget <- budget - 1
          match readExact 9 with
          | None -> budget <- 0
          | Some hdrBytes ->
            let length =
              (int hdrBytes.[0] <<< 16)
              ||| (int hdrBytes.[1] <<< 8)
              ||| (int hdrBytes.[2])
            let ftype = hdrBytes.[3]
            let payload =
              if length > 0 then readExact length else Some [||]
            if ftype = 7uy then
              sawGoAway <- true
              match payload with
              | Some p when p.Length >= 8 ->
                let errorCode =
                  ((uint32 p.[4]) <<< 24)
                  ||| ((uint32 p.[5]) <<< 16)
                  ||| ((uint32 p.[6]) <<< 8)
                  ||| (uint32 p.[7])
                Expect.equal errorCode 1u
                  "GOAWAY error code on unknown-frame-in-header-block must be PROTOCOL_ERROR"
              | _ -> failtest "GOAWAY payload truncated"
            else
              ()
        Expect.isTrue sawGoAway
          "server must send GOAWAY(PROTOCOL_ERROR) when an unknown frame interrupts a header block")

    testCase "server emits HTTP/2 GOAWAY(PROTOCOL_ERROR) on raw garbage that is not a valid HTTP request" <| fun _ ->
      // h2spec http2/3.5/2 reproduction. h2spec opens a raw TCP connection
      // and sends "INVALID CONNECTION PREFACE\r\n\r\n" without an h2c
      // upgrade negotiation. Suave's HTTP/1.1 request-line parser used to
      // accept "INVALID" / "CONNECTION" / "PREFACE" as method / path /
      // version, fail the Host-header check, and respond with HTTP/1.1
      // 400 Bad Request. h2spec then misparsed the 400 response bytes as
      // a truncated HTTP/2 frame header and reported "unexpected EOF".
      //
      // The fix: when the request line's version token does not start with
      // "HTTP/", write a real HTTP/2 GOAWAY(PROTOCOL_ERROR, last_stream_id=0)
      // directly to the transport and close the connection silently. This
      // satisfies h2spec's RFC 7540 §3.5 expectation while remaining a
      // best-effort signal for non-HTTP/2 clients sending malformed bytes.
      withHttpServer (fun port ->
        use client = new System.Net.Sockets.TcpClient()
        client.Connect(System.Net.IPAddress.Loopback, port)
        let stream = client.GetStream()
        let garbage =
          System.Text.Encoding.ASCII.GetBytes "INVALID CONNECTION PREFACE\r\n\r\n"
        stream.Write(garbage, 0, garbage.Length)
        stream.Flush()

        stream.ReadTimeout <- 5000
        // Read the first 9 bytes — the HTTP/2 frame header. They must
        // describe a GOAWAY (type=7) with the connection stream id (0).
        let buf : byte[] = Array.zeroCreate 9
        let mutable offset = 0
        let mutable closed = false
        while offset < buf.Length && not closed do
          let r =
            try stream.Read(buf, offset, buf.Length - offset)
            with _ -> 0
          if r <= 0 then closed <- true
          else offset <- offset + r
        Expect.isFalse closed
          "server must send a 17-byte GOAWAY frame, not a bare TCP FIN"
        let length =
          (int buf.[0] <<< 16) ||| (int buf.[1] <<< 8) ||| (int buf.[2])
        Expect.equal length 8 "GOAWAY payload length must be 8"
        Expect.equal buf.[3] 7uy "frame type must be GOAWAY (7)"
        Expect.equal buf.[4] 0uy "GOAWAY flags must be 0"
        // Stream id 0 (top bit reserved, must be unset).
        Expect.equal (int buf.[5] &&& 0x7f) 0 "GOAWAY stream id high byte = 0"
        Expect.equal buf.[6] 0uy "GOAWAY stream id mid-hi byte = 0"
        Expect.equal buf.[7] 0uy "GOAWAY stream id mid-lo byte = 0"
        Expect.equal buf.[8] 0uy "GOAWAY stream id low byte = 0"

        let payload : byte[] = Array.zeroCreate 8
        offset <- 0
        while offset < payload.Length && not closed do
          let r =
            try stream.Read(payload, offset, payload.Length - offset)
            with _ -> 0
          if r <= 0 then closed <- true
          else offset <- offset + r
        Expect.isFalse closed "GOAWAY payload must reach the wire intact"
        let errorCode =
          ((uint32 payload.[4]) <<< 24)
          ||| ((uint32 payload.[5]) <<< 16)
          ||| ((uint32 payload.[6]) <<< 8)
          ||| (uint32 payload.[7])
        Expect.equal errorCode 1u
          "GOAWAY error code on invalid preface must be PROTOCOL_ERROR (0x1)")
  ]

// ---------------------------------------------------------------------------
// Step 4 — ALPN h2 negotiation over TLS.
// Spins up a real HTTPS Suave server bound to an ephemeral port using the
// test certificate, then runs a `.NET` `SslStream` client that advertises
// ALPN and asserts the server selects "h2" when offered (and "http/1.1"
// otherwise). This validates that `SslTransport` advertises h2 first and
// honours the client's preference list (RFC 7301 / RFC 7540 §3.3).
// ---------------------------------------------------------------------------

[<Tests>]
let alpnTests (_ : SuaveConfig) =
  /// Build an in-memory self-signed certificate so the test does not depend
  /// on the (SHA-1, 1024-bit) `suave.p12` shipped for legacy compatibility,
  /// which modern OpenSSL rejects under default security levels.
  let loadTestCertificate () =
    use rsa = System.Security.Cryptography.RSA.Create(2048)
    let req =
      System.Security.Cryptography.X509Certificates.CertificateRequest(
        "CN=localhost",
        rsa,
        System.Security.Cryptography.HashAlgorithmName.SHA256,
        System.Security.Cryptography.RSASignaturePadding.Pkcs1)
    let sanBuilder =
      System.Security.Cryptography.X509Certificates.SubjectAlternativeNameBuilder()
    sanBuilder.AddIpAddress(System.Net.IPAddress.Loopback)
    sanBuilder.AddDnsName("localhost")
    req.CertificateExtensions.Add(sanBuilder.Build())
    let notBefore = System.DateTimeOffset.UtcNow.AddMinutes(-5.0)
    let notAfter = System.DateTimeOffset.UtcNow.AddHours(1.0)
    let cert = req.CreateSelfSigned(notBefore, notAfter)
    // Round-trip through PKCS#12 so the private key handle survives on every OS.
    let pfx = cert.Export(System.Security.Cryptography.X509Certificates.X509ContentType.Pkcs12)
    System.Security.Cryptography.X509Certificates.X509CertificateLoader
      .LoadPkcs12(pfx, (null : string))

  /// Grab a free localhost TCP port (0-binding then release).
  let getFreePort () =
    let l = new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    l.Start()
    let port = (l.LocalEndpoint :?> System.Net.IPEndPoint).Port
    l.Stop()
    port

  let connectAndNegotiate (port: int) (offered: string list) =
    let protocols =
      System.Collections.Generic.List<System.Net.Security.SslApplicationProtocol>(
        offered |> List.map (fun p -> System.Net.Security.SslApplicationProtocol p))
    use client = new System.Net.Sockets.TcpClient()
    client.Connect(System.Net.IPAddress.Loopback, port)
    let netStream = client.GetStream()
    // Accept the self-signed test certificate.
    let validate =
      System.Net.Security.RemoteCertificateValidationCallback(fun _ _ _ _ -> true)
    use ssl = new System.Net.Security.SslStream(netStream, false, validate)
    let opts = System.Net.Security.SslClientAuthenticationOptions()
    opts.TargetHost <- "localhost"
    opts.ApplicationProtocols <- protocols
    opts.EnabledSslProtocols <-
      System.Security.Authentication.SslProtocols.Tls12 |||
      System.Security.Authentication.SslProtocols.Tls13
    let cts = new System.Threading.CancellationTokenSource(System.TimeSpan.FromSeconds 10.0)
    ssl.AuthenticateAsClientAsync(opts, cts.Token).GetAwaiter().GetResult()
    ssl.NegotiatedApplicationProtocol

  /// Boot an HTTPS Suave server on an ephemeral loopback port, invoke `body`
  /// with that port, and tear the server down deterministically.
  let withTlsServer (body: int -> unit) =
    let cert = loadTestCertificate ()
    let port = getFreePort ()
    let cts = new System.Threading.CancellationTokenSource()
    let cfg =
      { defaultConfig with
          bindings = [ HttpBinding.create (HTTPS cert) System.Net.IPAddress.Loopback (uint16 port) ]
          cancellationToken = cts.Token }
    let ready, serverTask =
      Web.startWebServerAsync cfg (Suave.Successful.OK "alpn test")
    try
      ready |> Async.RunSynchronously |> ignore
      body port
    finally
      cts.Cancel()
      try serverTask.Wait(System.TimeSpan.FromSeconds 5.0) |> ignore with _ -> ()

  testList "Http2 ALPN" [
    testCase "server selects h2 when client offers [h2, http/1.1]" <| fun _ ->
      withTlsServer (fun port ->
        let negotiated = connectAndNegotiate port [ "h2"; "http/1.1" ]
        Expect.equal negotiated
                     System.Net.Security.SslApplicationProtocol.Http2
                     "server must select h2 when client offers it")

    testCase "server falls back to http/1.1 when client offers only http/1.1" <| fun _ ->
      withTlsServer (fun port ->
        let negotiated = connectAndNegotiate port [ "http/1.1" ]
        Expect.equal negotiated
                     System.Net.Security.SslApplicationProtocol.Http11
                     "server must select http/1.1 when h2 is not offered")
  ]

// ---------------------------------------------------------------------------
// Step 5 — Trailers (RFC 7540 §8.1, RFC 9113 §8.1).
// Covers the pure validator (each rejection case) and the public WebPart
// combinators that record response trailers on the HttpContext.
// ---------------------------------------------------------------------------

/// Shared between the trailer and push test lists: run a WebPart on a fresh
/// empty context and assert that it succeeded.
let private runWebPartOnEmpty (part: WebPart) =
  let ctx = HttpContext.empty
  match Async.RunSynchronously (part ctx) with
  | Some c -> c
  | None -> failwith "WebPart returned None"

[<Tests>]
let trailersTests (_ : SuaveConfig) =
  let runPart = runWebPartOnEmpty

  testList "Http2 trailers" [
    testCase "validate accepts an empty list" <| fun _ ->
      Expect.equal (Http2.Trailers.validate []) (Ok ()) "no fields = trivially valid"

    testCase "validate accepts ordinary fields" <| fun _ ->
      let result = Http2.Trailers.validate [ "x-checksum", "abc"; "expires", "0" ]
      Expect.equal result (Ok ()) "non-pseudo, non-connection-specific fields are allowed"

    testCase "validate rejects pseudo-header fields (RFC 7540 §8.1.2.1)" <| fun _ ->
      let result = Http2.Trailers.validate [ ":status", "200" ]
      Expect.equal result (Result.Error ProtocolError)
                   "pseudo-header in trailer block is a PROTOCOL_ERROR"

    testCase "validate rejects an empty name" <| fun _ ->
      Expect.equal (Http2.Trailers.validate [ "", "x" ]) (Result.Error ProtocolError)
                   "empty field name is a PROTOCOL_ERROR"

    testCase "validate rejects connection-specific field 'connection'" <| fun _ ->
      let result = Http2.Trailers.validate [ "Connection", "close" ]
      Expect.equal result (Result.Error ProtocolError)
                   "RFC 7540 §8.1.2.2 forbids 'Connection' in any header block"

    testCase "validate rejects connection-specific field 'transfer-encoding'" <| fun _ ->
      let result = Http2.Trailers.validate [ "transfer-encoding", "chunked" ]
      Expect.equal result (Result.Error ProtocolError) "RFC 7540 §8.1.2.2"

    testCase "validate rejects connection-specific field 'keep-alive'" <| fun _ ->
      let result = Http2.Trailers.validate [ "keep-alive", "timeout=5" ]
      Expect.equal result (Result.Error ProtocolError) "RFC 7540 §8.1.2.2"

    testCase "validate accepts TE: trailers" <| fun _ ->
      Expect.equal (Http2.Trailers.validate [ "TE", "trailers" ]) (Ok ())
                   "RFC 7540 §8.1.2.2: TE: trailers is the only legal TE value"

    testCase "validate accepts TE: TRAILERS (case-insensitive)" <| fun _ ->
      Expect.equal (Http2.Trailers.validate [ "te", "TRAILERS" ]) (Ok ())
                   "TE value comparison is case-insensitive"

    testCase "validate rejects TE with any other value" <| fun _ ->
      Expect.equal (Http2.Trailers.validate [ "te", "gzip" ])
                   (Result.Error ProtocolError)
                   "TE: gzip is forbidden in HTTP/2"

    testCase "validate reports the first violation" <| fun _ ->
      // Connection-specific is hit before the pseudo-header — the validator
      // walks the list in order.
      let result = Http2.Trailers.validate [ "Connection", "close"; ":status", "200" ]
      Expect.equal result (Result.Error ProtocolError) "first failure short-circuits"

    testCase "set records a trailer on the response" <| fun _ ->
      let ctx = runPart (Http2.Trailers.set "x-checksum" "abc")
      Expect.equal (Http2.Trailers.get ctx)
                   [ "x-checksum", "abc" ]
                   "set stores the (name,value) pair on userState"

    testCase "set replaces an earlier value with the same name (case-insensitive)" <| fun _ ->
      let ctx =
        HttpContext.empty
        |> (fun c -> Async.RunSynchronously (Http2.Trailers.set "X-Checksum" "old" c))
        |> Option.get
        |> (fun c -> Async.RunSynchronously (Http2.Trailers.set "x-checksum" "new" c))
        |> Option.get
      Expect.equal (Http2.Trailers.get ctx) [ "x-checksum", "new" ]
                   "later set with the same name wins, comparison is case-insensitive"

    testCase "set preserves insertion order across distinct names" <| fun _ ->
      let ctx =
        HttpContext.empty
        |> (fun c -> Async.RunSynchronously (Http2.Trailers.set "x-first" "1" c))
        |> Option.get
        |> (fun c -> Async.RunSynchronously (Http2.Trailers.set "x-second" "2" c))
        |> Option.get
      Expect.equal (Http2.Trailers.get ctx)
                   [ "x-first", "1"; "x-second", "2" ]
                   "trailers are returned in the order they were set"

    testCase "setMany replaces the entire list" <| fun _ ->
      let initial =
        HttpContext.empty
        |> (fun c -> Async.RunSynchronously (Http2.Trailers.set "x-old" "v" c))
        |> Option.get
      let ctx = Async.RunSynchronously (Http2.Trailers.setMany [ "x-new", "v" ] initial)
      Expect.equal (Http2.Trailers.get (Option.get ctx))
                   [ "x-new", "v" ]
                   "setMany overwrites previously-recorded trailers"

    testCase "get on a fresh context returns the empty list" <| fun _ ->
      Expect.equal (Http2.Trailers.get HttpContext.empty) []
                   "no trailers recorded yet"

    testCase "getRequest on a fresh context returns the empty list" <| fun _ ->
      Expect.equal (Http2.Trailers.getRequest HttpContext.empty) []
                   "no request trailers received yet"
  ]

// ---------------------------------------------------------------------------
// Step 5 — Server push (RFC 7540 §8.2). Pure helpers + WebPart recording.
// The wire-format emission of PUSH_PROMISE is gated on the prerequisite
// dispatch loop and is therefore exercised by future end-to-end tests.
// ---------------------------------------------------------------------------

[<Tests>]
let pushTests (_ : SuaveConfig) =
  let runPart = runWebPartOnEmpty

  testList "Http2 server push" [
    testCase "canPush honours peer SETTINGS_ENABLE_PUSH=true (default)" <| fun _ ->
      Expect.isTrue (Http2.Push.canPush defaultSetting)
                    "RFC 7540 §6.5.2: SETTINGS_ENABLE_PUSH defaults to 1"

    testCase "canPush returns false when peer disabled push" <| fun _ ->
      let s = { defaultSetting with enablePush = false }
      Expect.isFalse (Http2.Push.canPush s)
                     "SETTINGS_ENABLE_PUSH=0 forbids server push"

    testCase "withinMaxConcurrentStreams is unbounded when peer advertises no limit" <| fun _ ->
      Expect.isTrue (Http2.Push.withinMaxConcurrentStreams 1000 None)
                    "no SETTINGS_MAX_CONCURRENT_STREAMS = unlimited"

    testCase "withinMaxConcurrentStreams permits one more when under the limit" <| fun _ ->
      Expect.isTrue (Http2.Push.withinMaxConcurrentStreams 5 (Some 10))
                    "5 active streams < limit 10 = may push"

    testCase "withinMaxConcurrentStreams refuses at the limit" <| fun _ ->
      Expect.isFalse (Http2.Push.withinMaxConcurrentStreams 10 (Some 10))
                     "10 active streams == limit 10 = MUST NOT push"

    testCase "withinMaxConcurrentStreams refuses beyond the limit" <| fun _ ->
      Expect.isFalse (Http2.Push.withinMaxConcurrentStreams 11 (Some 10))
                     "back-pressure must be respected"

    testCase "nextPromisedStreamId starts at 2 and is monotonic" <| fun _ ->
      let counter = ref 0
      Expect.equal (Http2.Push.nextPromisedStreamId counter) (Some 2)
                   "RFC 7540 §5.1.1: server-initiated streams use even ids; first is 2"
      Expect.equal (Http2.Push.nextPromisedStreamId counter) (Some 4)
                   "second allocation is 4"
      Expect.equal (Http2.Push.nextPromisedStreamId counter) (Some 6)
                   "third allocation is 6"

    testCase "nextPromisedStreamId reports overflow as None" <| fun _ ->
      // Set the counter close to the legal max so the next +2 step overflows.
      let counter = ref 0x7ffffffe
      Expect.equal (Http2.Push.nextPromisedStreamId counter) None
                   "stream id space exhausted => GOAWAY territory"

    testCase "push records a promise on the response" <| fun _ ->
      let ctx = runPart (Http2.Push.push "/style.css" [ "accept", "text/css" ])
      let promises = Http2.Push.get ctx
      Expect.equal (List.length promises) 1 "exactly one promise"
      Expect.equal promises.[0].path "/style.css" "path preserved"
      Expect.equal promises.[0].headers [ "accept", "text/css" ] "headers preserved"

    testCase "push appends multiple promises in order" <| fun _ ->
      let ctx =
        HttpContext.empty
        |> (fun c -> Async.RunSynchronously (Http2.Push.push "/a.css" [] c))
        |> Option.get
        |> (fun c -> Async.RunSynchronously (Http2.Push.push "/b.js" [] c))
        |> Option.get
      let paths = Http2.Push.get ctx |> List.map (fun p -> p.path)
      Expect.equal paths [ "/a.css"; "/b.js" ] "promises recorded in order"

    testCase "get on a fresh context returns the empty list" <| fun _ ->
      Expect.equal (Http2.Push.get HttpContext.empty) []
                   "no promises recorded yet"
  ]

// ---------------------------------------------------------------------------
// Frame-level validation tests (RFC 7540 §4.1, §4.2, §6.x — covers the
// invariants enforced by the read loop before any per-type decoder runs).
// ---------------------------------------------------------------------------

[<Tests>]
let frameValidationTests (_ : SuaveConfig) =
  let hdr (t: byte) (flags: byte) (sid: int32) (len: int) =
    { length = len; ``type`` = t; flags = flags; streamIdentifier = sid }
  let noIdle (_: int32) = false
  let allIdle (_: int32) = true
  let maxFrame = 16384l

  testList "Http2 frame validation" [

    testCase "oversized frame is a connection FRAME_SIZE_ERROR" <| fun _ ->
      // DATA frame whose payload exceeds SETTINGS_MAX_FRAME_SIZE.
      let h = hdr 0uy 0uy 1 (int maxFrame + 1)
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError FrameSizeError)
                   "length > SETTINGS_MAX_FRAME_SIZE → GOAWAY FRAME_SIZE_ERROR"

    testCase "unknown frame type is silently ignored" <| fun _ ->
      let h = hdr 0xFFuy 0uy 1 4
      Expect.equal (validateFrame h h.length maxFrame noIdle) FvIgnoreUnknown
                   "RFC 7540 §4.1/§5.5: unknown frames are discarded"

    testCase "PRIORITY on stream 0 is a connection PROTOCOL_ERROR" <| fun _ ->
      let h = hdr 2uy 0uy 0 5
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError ProtocolError)
                   "RFC 7540 §6.3: PRIORITY on stream 0 → PROTOCOL_ERROR"

    testCase "PRIORITY with length != 5 is a stream FRAME_SIZE_ERROR" <| fun _ ->
      let h = hdr 2uy 0uy 7 6
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvStreamError (7, FrameSizeError))
                   "RFC 7540 §6.3: PRIORITY length != 5 → stream FRAME_SIZE_ERROR"

    testCase "RST_STREAM on stream 0 is a connection PROTOCOL_ERROR" <| fun _ ->
      let h = hdr 3uy 0uy 0 4
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError ProtocolError)
                   "RFC 7540 §6.4: RST_STREAM on stream 0 → PROTOCOL_ERROR"

    testCase "RST_STREAM on an idle stream is a connection PROTOCOL_ERROR" <| fun _ ->
      let h = hdr 3uy 0uy 5 4
      Expect.equal (validateFrame h h.length maxFrame allIdle)
                   (FvConnError ProtocolError)
                   "RFC 7540 §6.4: RST_STREAM on idle → PROTOCOL_ERROR"

    testCase "RST_STREAM with length != 4 is a connection FRAME_SIZE_ERROR" <| fun _ ->
      let h = hdr 3uy 0uy 1 5
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError FrameSizeError)
                   "RFC 7540 §6.4: RST_STREAM length != 4 → FRAME_SIZE_ERROR"

    testCase "SETTINGS on non-zero stream is a connection PROTOCOL_ERROR" <| fun _ ->
      let h = hdr 4uy 0uy 1 0
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError ProtocolError)
                   "RFC 7540 §6.5: SETTINGS on non-zero stream → PROTOCOL_ERROR"

    testCase "SETTINGS ACK with payload is a FRAME_SIZE_ERROR" <| fun _ ->
      let h = hdr 4uy 0x1uy 0 6
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError FrameSizeError)
                   "RFC 7540 §6.5: SETTINGS ACK with payload → FRAME_SIZE_ERROR"

    testCase "SETTINGS payload not a multiple of 6 is a FRAME_SIZE_ERROR" <| fun _ ->
      let h = hdr 4uy 0uy 0 7
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError FrameSizeError)
                   "RFC 7540 §6.5: SETTINGS length not multiple of 6 → FRAME_SIZE_ERROR"

    testCase "PUSH_PROMISE from client is a connection PROTOCOL_ERROR" <| fun _ ->
      let h = hdr 5uy 0uy 1 12
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError ProtocolError)
                   "RFC 7540 §8.2: client PUSH_PROMISE → PROTOCOL_ERROR"

    testCase "PING with length != 8 is a connection FRAME_SIZE_ERROR" <| fun _ ->
      let h = hdr 6uy 0uy 0 6
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError FrameSizeError)
                   "RFC 7540 §6.7: PING length != 8 → FRAME_SIZE_ERROR"

    testCase "PING with non-zero stream is a connection PROTOCOL_ERROR" <| fun _ ->
      let h = hdr 6uy 0uy 1 8
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError ProtocolError)
                   "RFC 7540 §6.7: PING on non-zero stream → PROTOCOL_ERROR"

    testCase "WINDOW_UPDATE with length != 4 is a FRAME_SIZE_ERROR" <| fun _ ->
      let h = hdr 8uy 0uy 0 3
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError FrameSizeError)
                   "RFC 7540 §6.9: WINDOW_UPDATE length != 4 → FRAME_SIZE_ERROR"

    testCase "DATA on stream 0 is a connection PROTOCOL_ERROR" <| fun _ ->
      let h = hdr 0uy 0uy 0 4
      Expect.equal (validateFrame h h.length maxFrame noIdle)
                   (FvConnError ProtocolError)
                   "RFC 7540 §6.1: DATA on stream 0 → PROTOCOL_ERROR"

    testCase "DATA on an idle stream is a connection PROTOCOL_ERROR" <| fun _ ->
      let h = hdr 0uy 0uy 1 4
      Expect.equal (validateFrame h h.length maxFrame allIdle)
                   (FvConnError ProtocolError)
                   "RFC 7540 §5.1: DATA on idle stream → PROTOCOL_ERROR"

    testCase "WINDOW_UPDATE on an idle stream is a connection PROTOCOL_ERROR" <| fun _ ->
      let h = hdr 8uy 0uy 1 4
      Expect.equal (validateFrame h h.length maxFrame allIdle)
                   (FvConnError ProtocolError)
                   "RFC 7540 §5.1: WINDOW_UPDATE on idle stream → PROTOCOL_ERROR"

    testCase "WINDOW_UPDATE on stream 0 is accepted regardless of stream table" <| fun _ ->
      let h = hdr 8uy 0uy 0 4
      Expect.equal (validateFrame h h.length maxFrame allIdle) FvAccept
                   "WINDOW_UPDATE on connection-level stream 0 must not be flagged idle"

    testCase "valid HEADERS is accepted" <| fun _ ->
      let h = hdr 1uy 0x4uy 1 8
      Expect.equal (validateFrame h h.length maxFrame noIdle) FvAccept
                   "well-formed HEADERS frame should be accepted"

    // Build a 6-byte SETTINGS entry (id, value) in network byte order.
    let entry (id: int) (value: uint32) =
      [| byte (id >>> 8); byte id
         byte (value >>> 24); byte (value >>> 16)
         byte (value >>> 8); byte value |]

    testCase "validateSettingsValues: ENABLE_PUSH = 0 is OK" <| fun _ ->
      Expect.equal (validateSettingsValues (entry 2 0u)) (Ok ())
                   "ENABLE_PUSH = 0 should be valid"

    testCase "validateSettingsValues: ENABLE_PUSH = 1 is OK" <| fun _ ->
      Expect.equal (validateSettingsValues (entry 2 1u)) (Ok ())
                   "ENABLE_PUSH = 1 should be valid"

    testCase "validateSettingsValues: ENABLE_PUSH = 2 is PROTOCOL_ERROR" <| fun _ ->
      Expect.equal (validateSettingsValues (entry 2 2u))
                   (Result.Error ProtocolError)
                   "RFC 7540 §6.5.2: ENABLE_PUSH > 1 → PROTOCOL_ERROR"

    testCase "validateSettingsValues: MAX_FRAME_SIZE < 2^14 is PROTOCOL_ERROR" <| fun _ ->
      Expect.equal (validateSettingsValues (entry 5 1u))
                   (Result.Error ProtocolError)
                   "RFC 7540 §6.5.2: MAX_FRAME_SIZE < 2^14 → PROTOCOL_ERROR"

    testCase "validateSettingsValues: MAX_FRAME_SIZE > 2^24-1 is PROTOCOL_ERROR" <| fun _ ->
      Expect.equal (validateSettingsValues (entry 5 16777216u))
                   (Result.Error ProtocolError)
                   "RFC 7540 §6.5.2: MAX_FRAME_SIZE > 2^24-1 → PROTOCOL_ERROR"

    testCase "validateSettingsValues: MAX_FRAME_SIZE at boundaries is OK" <| fun _ ->
      Expect.equal (validateSettingsValues (entry 5 16384u)) (Ok ()) "lower bound"
      Expect.equal (validateSettingsValues (entry 5 16777215u)) (Ok ()) "upper bound"

    testCase "validateSettingsValues: INITIAL_WINDOW_SIZE > 2^31-1 is FLOW_CONTROL_ERROR" <| fun _ ->
      Expect.equal (validateSettingsValues (entry 4 2147483648u))
                   (Result.Error FlowControlError)
                   "RFC 7540 §6.5.2: INITIAL_WINDOW_SIZE > 2^31-1 → FLOW_CONTROL_ERROR"

    testCase "validateSettingsValues: unknown identifiers are ignored" <| fun _ ->
      // RFC 7540 §6.5.2: unknown identifiers MUST be ignored.
      Expect.equal (validateSettingsValues (entry 0xFF 12345u)) (Ok ())
                   "RFC 7540 §6.5.2: unknown setting identifiers should be ignored"
  ]

// ---------------------------------------------------------------------------
// SocketTask responses over HTTP/2.
// `SocketTask` writers produce HTTP/1.1-shaped output (extra header lines, a
// blank line, then the body — chunk-framed under `Transfer-Encoding:
// chunked`). `Http1Adapter.ResponseParser` turns that back into HEADERS and
// DATA; the end-to-end tests fetch real files and streams with HttpClient
// over h2c prior knowledge and over TLS + ALPN.
// ---------------------------------------------------------------------------

[<Tests>]
let http1AdapterTests (_ : SuaveConfig) =
  let ascii (s: string) = System.Text.Encoding.ASCII.GetBytes s
  let bodyOf (parts: seq<Http1Adapter.ResponsePart>) =
    parts
    |> Seq.choose (function Http1Adapter.Body b -> Some b | _ -> None)
    |> Array.concat
    |> System.Text.Encoding.ASCII.GetString
  let heads (parts: seq<Http1Adapter.ResponsePart>) =
    parts |> Seq.choose (function Http1Adapter.Head (s, h) -> Some (s, h) | _ -> None) |> List.ofSeq
  /// Feed `writes` one by one, then complete; returns every part produced.
  let run (p: Http1Adapter.ResponseParser) (writes: string list) =
    [ for w in writes do yield! p.Feed(ascii w)
      yield! p.Complete() ]

  testList "Http2 SocketTask adapter" [
    testCase "header lines then body" <| fun _ ->
      let p = Http1Adapter.ResponseParser(false, false)
      let parts = run p [ "Content-Length: 5\r\n"; "\r\n"; "hel"; "lo" ]
      Expect.equal (heads parts) [ None, [ "Content-Length", "5" ] ] "one head with the extra header"
      Expect.equal (bodyOf parts) "hello" "body passes through"

    testCase "head split across writes, body in the same write" <| fun _ ->
      let p = Http1Adapter.ResponseParser(false, false)
      let parts = run p [ "X-A: 1\r"; "\nX-B:  two \r\n\r"; "\nbody" ]
      Expect.equal (heads parts) [ None, [ "X-A", "1"; "X-B", "two" ] ] "both headers, trimmed"
      Expect.equal (bodyOf parts) "body" "body after the blank line"

    testCase "chunk framing is removed" <| fun _ ->
      let p = Http1Adapter.ResponseParser(true, false)
      let parts = run p [ "\r\n"; "5\r\nhel"; "lo\r\n"; "6;ext=1\r\n world\r\n"; "0\r\n\r\n"; "ignored" ]
      Expect.equal (heads parts) [ None, [] ] "empty head"
      Expect.equal (bodyOf parts) "hello world" "de-chunked body"

    testCase "Transfer-Encoding written by the task itself switches to chunked" <| fun _ ->
      let p = Http1Adapter.ResponseParser(false, false)
      let parts = run p [ "Transfer-Encoding: chunked\r\n\r\n3\r\nabc\r\n0\r\n\r\n" ]
      Expect.equal (bodyOf parts) "abc" "de-chunked body"

    testCase "status line is parsed when the task writes the preamble" <| fun _ ->
      let p = Http1Adapter.ResponseParser(false, true)
      let parts = run p [ "HTTP/1.1 201 Created\r\nX-A: 1\r\n\r\nok" ]
      Expect.equal (heads parts) [ Some 201, [ "X-A", "1" ] ] "status and header"
      Expect.equal (bodyOf parts) "ok" "body"

    testCase "a task that never ends its header block still yields a head" <| fun _ ->
      let p = Http1Adapter.ResponseParser(false, false)
      let parts = run p [ "Content-Length: 0\r\n" ]
      Expect.equal (heads parts) [ None, [ "Content-Length", "0" ] ] "head from Complete"
      let empty = run (Http1Adapter.ResponseParser(false, false)) []
      Expect.equal (heads empty) [ None, [] ] "empty head for a silent task"

    testCase "malformed chunk size raises" <| fun _ ->
      let p = Http1Adapter.ResponseParser(true, false)
      Expect.throws (fun () -> p.Feed(ascii "\r\nzz\r\n") |> ignore) "bad hex"

    testCase "toHttp2Headers drops connection-specific headers" <| fun _ ->
      let hs =
        Http1Adapter.toHttp2Headers 200
          [ "Content-Type", "text/plain"; "Transfer-Encoding", "chunked"; "Connection", "keep-alive"
            "Keep-Alive", "timeout=5"; "Proxy-Connection", "x"; "Upgrade", "h2c"; "Content-Length", "3" ]
      Expect.equal hs [ ":status", "200"; "Content-Type", "text/plain" ]
        "only the status and content-type survive (content-length is dropped for chunked)"
  ]

[<Tests>]
let http2SocketTaskIntegrationTests (_ : SuaveConfig) =
  let getFreePort () =
    let l = new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    l.Start()
    let port = (l.LocalEndpoint :?> System.Net.IPEndPoint).Port
    l.Stop()
    port

  let createTestCertificate () =
    use rsa = System.Security.Cryptography.RSA.Create(2048)
    let req =
      System.Security.Cryptography.X509Certificates.CertificateRequest(
        "CN=localhost", rsa,
        System.Security.Cryptography.HashAlgorithmName.SHA256,
        System.Security.Cryptography.RSASignaturePadding.Pkcs1)
    let san = System.Security.Cryptography.X509Certificates.SubjectAlternativeNameBuilder()
    san.AddIpAddress(System.Net.IPAddress.Loopback)
    san.AddDnsName("localhost")
    req.CertificateExtensions.Add(san.Build())
    let cert = req.CreateSelfSigned(DateTimeOffset.UtcNow.AddMinutes(-5.0), DateTimeOffset.UtcNow.AddHours(1.0))
    let pfx = cert.Export(System.Security.Cryptography.X509Certificates.X509ContentType.Pkcs12)
    System.Security.Cryptography.X509Certificates.X509CertificateLoader.LoadPkcs12(pfx, (null : string))

  let dir = Path.Combine(Path.GetTempPath(), "suave-h2-sockettask-" + Guid.NewGuid().ToString("N"))
  Directory.CreateDirectory dir |> ignore
  let smallText = "hello from a file\n"
  let smallFile = Path.Combine(dir, "hello.txt")
  File.WriteAllText(smallFile, smallText)
  // Larger than the default 65,535-byte flow-control window and than the
  // 16 KiB default frame size, so DATA must be split and window updates awaited.
  let largeText = String.replicate 20000 "0123456789abcdef\n"
  let largeFile = Path.Combine(dir, "large.txt")
  File.WriteAllText(largeFile, largeText)
  let streamText = String.replicate 500 "streamed bytes; "
  let utf8 (s: string) = System.Text.Encoding.UTF8.GetBytes s
  let makeStream () = async { return (new MemoryStream(utf8 streamText) :> System.IO.Stream) }

  // Set once the endless SSE writer below notices its stream was reset.
  let sseWriterStopped = new System.Threading.ManualResetEventSlim(false)

  let app : WebPart =
    Suave.WebPart.choose [
      (Filters.path "/bytes") >=> (Successful.OK "hello from bytes\n")
      (Filters.path "/file") >=> (Files.file smallFile)
      (Filters.path "/large") >=> (Files.file largeFile)
      (Filters.path "/stream") >=> (Suave.Stream.okStream (makeStream ()))
      (Filters.path "/stream-chunked") >=> (Suave.Stream.okStreamChunked (makeStream ()))
      (Filters.path "/te-chunked") >=> Writers.setStatus HTTP_200 >=>
        (TransferEncoding.chunked (fun conn -> task {
          do! conn.writeChunk (utf8 "first,")
          do! conn.writeChunk (utf8 "second")
          do! conn.asyncWriteLn "0"
          do! conn.asyncWriteLn ""
          do! conn.flush () }))
      (Filters.path "/raw") >=>
        (fun ctx ->
          let write (conn: Sockets.Connection, _) = task {
            let! _ = conn.transport.write (Memory<byte>(utf8 "Content-Length: 11\r\n\r\nraw written"))
            () }
          async.Return (Some { ctx with response = { ctx.response with status = HTTP_200.status; content = SocketTask write } }))
      (Filters.path "/sse") >=>
        (EventSource.handShake (fun out -> task {
          for i in 1 .. 3 do
            do! EventSource.send out (EventSource.Message.create (string i) (sprintf "event %d" i)) }))
      (Filters.path "/sse-endless") >=>
        (EventSource.handShake (fun out -> task {
          do! EventSource.send out (EventSource.Message.create "1" "first")
          let mutable running = true
          let mutable ticks = 0
          // Heartbeat until the write fails (the client reset the stream);
          // give up after ~20s so a regression cannot hang the run.
          while running && ticks < 400 do
            do! System.Threading.Tasks.Task.Delay 50
            let! r = out.transport.write (Memory<byte>(utf8 ": ping\n\n"))
            ticks <- ticks + 1
            match r with
            | Ok () -> ()
            | Result.Error _ -> running <- false
          if not running then sseWriterStopped.Set() }))
    ]

  let withServer (configure: SuaveConfig -> SuaveConfig) (scheme: Protocol) (body: int -> unit) =
    let port = getFreePort ()
    let cts = new System.Threading.CancellationTokenSource()
    let cfg =
      configure
        { defaultConfig with
            bindings = [ HttpBinding.create scheme System.Net.IPAddress.Loopback (uint16 port) ]
            compressedFilesFolder = Some dir
            cancellationToken = cts.Token }
    let ready, serverTask = Web.startWebServerAsync cfg app
    try
      ready |> Async.RunSynchronously |> ignore
      body port
    finally
      cts.Cancel()
      try serverTask.Wait(TimeSpan.FromSeconds 5.0) |> ignore with _ -> ()

  let newClient () =
    let handler = new System.Net.Http.SocketsHttpHandler()
    handler.SslOptions.RemoteCertificateValidationCallback <-
      System.Net.Security.RemoteCertificateValidationCallback(fun _ _ _ _ -> true)
    let client = new System.Net.Http.HttpClient(handler)
    client.Timeout <- TimeSpan.FromSeconds 20.0
    client

  /// GET `url` over exactly HTTP/2; returns (status, body bytes, response).
  let getH2 (client: System.Net.Http.HttpClient) (url: string) =
    use req = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, url)
    req.Version <- System.Net.HttpVersion.Version20
    req.VersionPolicy <- System.Net.Http.HttpVersionPolicy.RequestVersionExact
    let resp = client.SendAsync(req).GetAwaiter().GetResult()
    Expect.equal resp.Version System.Net.HttpVersion.Version20 "response must be HTTP/2"
    let body = resp.Content.ReadAsByteArrayAsync().GetAwaiter().GetResult()
    resp.StatusCode, body, resp

  let expectText (client: System.Net.Http.HttpClient) url (expected: string) =
    let status, body, resp = getH2 client url
    Expect.equal status System.Net.HttpStatusCode.OK (sprintf "%s status" url)
    Expect.equal (System.Text.Encoding.UTF8.GetString body) expected (sprintf "%s body" url)
    resp

  let h2c f = withServer id HTTP (fun port -> f (sprintf "http://127.0.0.1:%d" port))

  testSequenced <| testList "Http2 SocketTask responses" [
    testCase "Bytes content over h2c (baseline)" <| fun _ ->
      h2c (fun baseUrl ->
        use client = newClient ()
        expectText client (baseUrl + "/bytes") "hello from bytes\n" |> ignore)

    testCase "Files.file over h2c" <| fun _ ->
      h2c (fun baseUrl ->
        use client = newClient ()
        let resp = expectText client (baseUrl + "/file") smallText
        Expect.equal resp.Content.Headers.ContentLength (Nullable (int64 smallText.Length))
          "Content-Length written by the file task reaches the HEADERS frame"
        Expect.equal (string resp.Content.Headers.ContentType) "text/plain" "mime type")

    testCase "Files.file larger than the flow-control window over h2c" <| fun _ ->
      h2c (fun baseUrl ->
        use client = newClient ()
        expectText client (baseUrl + "/large") largeText |> ignore)

    testCase "Files.file with gzip over h2c" <| fun _ ->
      h2c (fun baseUrl ->
        use client = newClient ()
        client.DefaultRequestHeaders.AcceptEncoding.ParseAdd "gzip"
        let status, body, resp = getH2 client (baseUrl + "/large")
        Expect.equal status System.Net.HttpStatusCode.OK "status"
        Expect.contains resp.Content.Headers.ContentEncoding "gzip" "body was gzip-encoded"
        Expect.equal resp.Content.Headers.ContentLength (Nullable (int64 body.Length))
          "Content-Length matches the compressed body"
        use gz = new System.IO.Compression.GZipStream(new MemoryStream(body), System.IO.Compression.CompressionMode.Decompress)
        use reader = new StreamReader(gz)
        Expect.equal (reader.ReadToEnd()) largeText "decompressed body")

    testCase "Stream.okStream over h2c" <| fun _ ->
      h2c (fun baseUrl ->
        use client = newClient ()
        expectText client (baseUrl + "/stream") streamText |> ignore)

    testCase "Stream.okStreamChunked over h2c has no chunk framing or Transfer-Encoding" <| fun _ ->
      h2c (fun baseUrl ->
        use client = newClient ()
        let resp = expectText client (baseUrl + "/stream-chunked") streamText
        Expect.isFalse (resp.Headers.TransferEncodingChunked.GetValueOrDefault false)
          "Transfer-Encoding must not be sent over HTTP/2")

    testCase "TransferEncoding.chunked over h2c" <| fun _ ->
      h2c (fun baseUrl ->
        use client = newClient ()
        expectText client (baseUrl + "/te-chunked") "first,second" |> ignore)

    testCase "custom SocketTask writing through transport.write over h2c" <| fun _ ->
      h2c (fun baseUrl ->
        use client = newClient ()
        expectText client (baseUrl + "/raw") "raw written" |> ignore)

    testCase "EventSource.handShake over h2c delivers the events" <| fun _ ->
      h2c (fun baseUrl ->
        use client = newClient ()
        let _, body, resp = getH2 client (baseUrl + "/sse")
        let text = System.Text.Encoding.UTF8.GetString body
        Expect.equal (string resp.Content.Headers.ContentType) "text/event-stream; charset=utf-8" "content type"
        for i in 1 .. 3 do
          Expect.stringContains text (sprintf "id: %d\ndata: event %d\n\n" i i) (sprintf "event %d" i))

    testCase "endless EventSource streams incrementally and stops when the client resets" <| fun _ ->
      h2c (fun baseUrl ->
        use client = newClient ()
        sseWriterStopped.Reset()
        use req = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, baseUrl + "/sse-endless")
        req.Version <- System.Net.HttpVersion.Version20
        req.VersionPolicy <- System.Net.Http.HttpVersionPolicy.RequestVersionExact
        let resp = client.SendAsync(req, System.Net.Http.HttpCompletionOption.ResponseHeadersRead).GetAwaiter().GetResult()
        let stream = resp.Content.ReadAsStreamAsync().GetAwaiter().GetResult()
        let reader = new StreamReader(stream)
        let mutable line = reader.ReadLine()
        while line <> null && line <> "data: first" do
          line <- reader.ReadLine()
        Expect.equal line "data: first" "first event arrives while the stream is still open"
        // Abandon the stream: HttpClient resets it with RST_STREAM.
        resp.Dispose()
        Expect.isTrue (sseWriterStopped.Wait(TimeSpan.FromSeconds 10.0))
          "the writer sees failed writes once the stream is reset")

    testCase "Files.file and okStreamChunked over TLS with ALPN h2" <| fun _ ->
      let cert = createTestCertificate ()
      withServer id (HTTPS cert) (fun port ->
        use client = newClient ()
        let baseUrl = sprintf "https://localhost:%d" port
        expectText client (baseUrl + "/file") smallText |> ignore
        expectText client (baseUrl + "/large") largeText |> ignore
        expectText client (baseUrl + "/stream-chunked") streamText |> ignore)

    testCase "http2Enabled = false: TLS negotiates HTTP/1.1" <| fun _ ->
      let cert = createTestCertificate ()
      withServer (fun c -> c.withHttp2Enabled false) (HTTPS cert) (fun port ->
        use client = newClient ()
        use req = new System.Net.Http.HttpRequestMessage(System.Net.Http.HttpMethod.Get, sprintf "https://localhost:%d/file" port)
        req.Version <- System.Net.HttpVersion.Version20
        req.VersionPolicy <- System.Net.Http.HttpVersionPolicy.RequestVersionOrLower
        use resp = client.SendAsync(req).GetAwaiter().GetResult()
        Expect.equal resp.Version System.Net.HttpVersion.Version11 "ALPN must not offer h2"
        Expect.equal (resp.Content.ReadAsStringAsync().GetAwaiter().GetResult()) smallText "body")

    testCase "http2Enabled = false: h2c prior knowledge is refused" <| fun _ ->
      withServer (fun c -> c.withHttp2Enabled false) HTTP (fun port ->
        use client = newClient ()
        Expect.throwsT<System.Net.Http.HttpRequestException>
          (fun () -> getH2 client (sprintf "http://127.0.0.1:%d/bytes" port) |> ignore)
          "an HTTP/2-only request cannot succeed")

    testCase "http2Enabled = false: h2c upgrade is ignored" <| fun _ ->
      withServer (fun c -> c.withHttp2Enabled false) HTTP (fun port ->
        use tcp = new System.Net.Sockets.TcpClient()
        tcp.Connect(System.Net.IPAddress.Loopback, port)
        let s = tcp.GetStream()
        s.ReadTimeout <- 5000
        let request =
          "GET /bytes HTTP/1.1\r\nHost: localhost\r\nConnection: Upgrade, HTTP2-Settings\r\n" +
          "Upgrade: h2c\r\nHTTP2-Settings: \r\n\r\n"
        let bytes = System.Text.Encoding.ASCII.GetBytes request
        s.Write(bytes, 0, bytes.Length)
        let reader = new StreamReader(s)
        Expect.equal (reader.ReadLine()) "HTTP/1.1 200 OK" "served as plain HTTP/1.1")

    testCase "h2c upgrade 101 response has no Content-Type" <| fun _ ->
      h2c (fun baseUrl ->
        let port = Uri(baseUrl).Port
        use tcp = new System.Net.Sockets.TcpClient()
        tcp.Connect(System.Net.IPAddress.Loopback, port)
        let s = tcp.GetStream()
        s.ReadTimeout <- 5000
        let request =
          "GET /bytes HTTP/1.1\r\nHost: localhost\r\nConnection: Upgrade, HTTP2-Settings\r\n" +
          "Upgrade: h2c\r\nHTTP2-Settings: \r\n\r\n"
        let bytes = System.Text.Encoding.ASCII.GetBytes request
        s.Write(bytes, 0, bytes.Length)
        // Read the HTTP/1.1 head byte by byte up to the blank line.
        let head = System.Text.StringBuilder()
        while not (head.ToString().EndsWith "\r\n\r\n") do
          let b = s.ReadByte()
          if b < 0 then failtest "connection closed before the 101 head ended"
          head.Append(char b) |> ignore
        let text = head.ToString()
        Expect.stringStarts text "HTTP/1.1 101" "switching protocols"
        Expect.isFalse (text.ToLowerInvariant().Contains "content-type") (sprintf "no Content-Type in:\n%s" text))
  ]

// HTTP/2 requests carry the binding they arrived on, as HTTP/1.1 requests do,
// so `request.binding.scheme.secure` and `request.url` are right for them.
[<Tests>]
let http2RequestBindingTests (_ : SuaveConfig) =
  testList "Http2 request binding" [
    testCase "an h2c request reports the binding it arrived on" <| fun _ ->
      let l = new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
      l.Start()
      let port = (l.LocalEndpoint :?> System.Net.IPEndPoint).Port
      l.Stop()
      let binding = HttpBinding.create HTTP System.Net.IPAddress.Loopback (uint16 port)
      let cts = new System.Threading.CancellationTokenSource()
      let cfg = { defaultConfig with bindings = [ binding ]; cancellationToken = cts.Token }
      let app = Suave.Http.context (fun c -> Suave.Successful.OK (sprintf "%s %O" c.request.httpVersion c.request.binding))
      let ready, serverTask = Web.startWebServerAsync cfg app
      try
        ready |> Async.RunSynchronously |> ignore
        use client = new System.Net.Http.HttpClient()
        use request =
          new System.Net.Http.HttpRequestMessage(
            System.Net.Http.HttpMethod.Get, sprintf "http://127.0.0.1:%d/" port,
            Version = System.Net.HttpVersion.Version20,
            VersionPolicy = System.Net.Http.HttpVersionPolicy.RequestVersionExact)
        use response = client.SendAsync(request).Result
        let body = response.Content.ReadAsStringAsync().Result
        Expect.equal body (sprintf "HTTP/2.0 %O" binding) "should report the server's binding"
      finally
        cts.Cancel()
        try serverTask.Wait(System.TimeSpan.FromSeconds 5.0) |> ignore with _ -> ()
  ]

// ---------------------------------------------------------------------------
// Hardening: frame size before allocation, body and stream limits, reset and
// no-progress budgets, stream pruning, header validation.
// ---------------------------------------------------------------------------

/// A 32-bit error code at `offset` in a RST_STREAM or GOAWAY payload.
let private errorCode (p: byte[]) (offset: int) =
  (uint32 p.[offset] <<< 24) ||| (uint32 p.[offset + 1] <<< 16) ||| (uint32 p.[offset + 2] <<< 8) ||| uint32 p.[offset + 3]

/// A raw HTTP/2 client over prior knowledge, for driving a server frame by frame.
type private H2RawClient(port: int) =
  let client = new System.Net.Sockets.TcpClient()
  do client.Connect(System.Net.IPAddress.Loopback, port)
  let stream = client.GetStream()
  do stream.ReadTimeout <- 5000
  let encoder = newDynamicTableForEncoding 4096
  let decoder = newDynamicTableForDecoding 4096 4096

  let readExact n =
    let buf : byte[] = Array.zeroCreate n
    let mutable offset = 0
    let mutable closed = false
    while offset < n && not closed do
      let r = try stream.Read(buf, offset, n - offset) with _ -> 0
      if r <= 0 then closed <- true else offset <- offset + r
    if closed then None else Some buf

  do
    let preface = System.Text.Encoding.ASCII.GetBytes connectionPreface
    stream.Write(preface, 0, preface.Length)

  member _.Send (ftype: byte) (flags: byte) (streamId: int) (payload: byte[]) =
    let n = payload.Length
    let head =
      [| byte (n >>> 16); byte (n >>> 8); byte n; ftype; flags
         byte ((streamId >>> 24) &&& 0x7f); byte (streamId >>> 16); byte (streamId >>> 8); byte streamId |]
    stream.Write(Array.append head payload, 0, head.Length + n)

  /// HEADERS for a GET (or `meth`) of `path`, with END_HEADERS and optionally END_STREAM.
  member x.Request (streamId: int) (meth: string) (path: string) (extra: (string * string) list) (endStream: bool) =
    let block =
      encodeHpackHeaderBlock encoder
        ([ ":method", meth; ":scheme", "http"; ":authority", "localhost"; ":path", path ] @ extra)
    x.Send 1uy (if endStream then 0x5uy else 0x4uy) streamId block

  member x.RstStream (streamId: int) = x.Send 3uy 0uy streamId [| 0uy; 0uy; 0uy; 8uy |]

  /// Write raw bytes, e.g. a frame header whose payload is never sent.
  member _.Raw (bytes: byte[]) = stream.Write(bytes, 0, bytes.Length)

  /// The next frame as (type, flags, stream id, payload), or None once closed.
  member _.Read () =
    match readExact 9 with
    | None -> None
    | Some h ->
      let length = (int h.[0] <<< 16) ||| (int h.[1] <<< 8) ||| int h.[2]
      let sid = ((int h.[5] &&& 0x7f) <<< 24) ||| (int h.[6] <<< 16) ||| (int h.[7] <<< 8) ||| int h.[8]
      let payload = if length = 0 then Some [||] else readExact length
      payload |> Option.map (fun p -> h.[3], h.[4], sid, p)

  /// Read frames until one satisfies `pick`, returning its result; None if the
  /// connection closes first.
  member x.ReadUntil (pick: byte * byte * int * byte[] -> 'a option) =
    let mutable result = None
    let mutable go = true
    while go do
      match x.Read() with
      | None -> go <- false
      | Some f ->
        match pick f with
        | Some r -> result <- Some r; go <- false
        | None -> ()
    result

  /// The :status of the response HEADERS on `streamId`.
  member x.StatusOn (streamId: int) =
    x.ReadUntil (fun (t, _, sid, p) ->
      if t = 1uy && sid = streamId then
        Hpack.decodeHeader decoder p |> List.tryFind (fun (n, _) -> n = ":status") |> Option.map snd
      else None)

  /// The error code of the next RST_STREAM on `streamId`.
  member x.ResetOn (streamId: int) =
    x.ReadUntil (fun (t, _, sid, p) -> if t = 3uy && sid = streamId then Some (errorCode p 0) else None)

  /// The increment of the next WINDOW_UPDATE on `streamId`.
  member x.WindowUpdateOn (streamId: int) =
    x.ReadUntil (fun (t, _, sid, p) ->
      if t = 8uy && sid = streamId then
        Some (((int p.[0] &&& 0x7f) <<< 24) ||| (int p.[1] <<< 16) ||| (int p.[2] <<< 8) ||| int p.[3])
      else None)

  /// The error code of the GOAWAY the server sends.
  member x.GoAway () =
    x.ReadUntil (fun (t, _, _, p) -> if t = 7uy then Some (errorCode p 4) else None)

  interface IDisposable with member _.Dispose() = client.Dispose()

[<Tests>]
let http2HardeningTests (_ : SuaveConfig) =
  let freePort () =
    let l = new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    l.Start()
    let port = (l.LocalEndpoint :?> System.Net.IPEndPoint).Port
    l.Stop()
    port

  /// Run `body` against a server for `app` with `maxContentLength`, after
  /// setting the HTTP/2 limits (restored afterwards).
  let withServer (maxContentLength: int) (streams: int) (resets: int) (noProgress: int) (app: WebPart) (body: int -> unit) =
    let saved = Http2.maxConcurrentStreams, Http2.maxStreamResetsPerWindow, Http2.maxNoProgressFramesPerWindow
    Http2.maxConcurrentStreams <- streams
    Http2.maxStreamResetsPerWindow <- resets
    Http2.maxNoProgressFramesPerWindow <- noProgress
    let port = freePort ()
    let cts = new System.Threading.CancellationTokenSource()
    let cfg =
      { defaultConfig with
          bindings = [ HttpBinding.create HTTP System.Net.IPAddress.Loopback (uint16 port) ]
          maxContentLength = maxContentLength
          hideStartupMessage = true
          cancellationToken = cts.Token }
    let ready, serverTask = Web.startWebServerAsync cfg app
    try
      ready |> Async.RunSynchronously |> ignore
      body port
    finally
      cts.Cancel()
      try serverTask.Wait(TimeSpan.FromSeconds 5.0) |> ignore with _ -> ()
      let a, b, c = saved
      Http2.maxConcurrentStreams <- a
      Http2.maxStreamResetsPerWindow <- b
      Http2.maxNoProgressFramesPerWindow <- c

  let ok = Successful.OK "ok"
  let frameSizeError, refusedStream, enhanceYourCalm, protocolError, noError = 6u, 7u, 11u, 1u, 0u

  testSequenced <| testList "Http2 hardening" [
    testCase "a frame larger than SETTINGS_MAX_FRAME_SIZE is refused from its header" <| fun _ ->
      withServer 1000 100 200 1000 ok (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        // Announce a 16 MiB frame and send none of it: the server must answer
        // at once rather than wait for (and allocate) the payload.
        c.Raw [| 0xFFuy; 0xFFuy; 0xFFuy; 0uy; 0uy; 0uy; 0uy; 0uy; 1uy |]
        Expect.equal (c.GoAway()) (Some frameSizeError) "GOAWAY(FRAME_SIZE_ERROR) without the payload")

    testCase "a body larger than maxContentLength gets 413 and is never dispatched" <| fun _ ->
      let dispatched = ref 0
      let app : WebPart = fun ctx -> (Threading.Interlocked.Increment &dispatched.contents |> ignore; ok ctx)
      withServer 10 100 200 1000 app (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "POST" "/" [] false
        c.Send 0uy 0uy 1 (Array.zeroCreate 8)
        c.Send 0uy 1uy 1 (Array.zeroCreate 8)
        Expect.equal (c.StatusOn 1) (Some "413") "413 on the stream"
        Expect.equal (c.ResetOn 1) (Some noError) "then RST_STREAM(NO_ERROR)"
        // The connection is still usable.
        c.Request 3 "GET" "/" [] true
        Expect.equal (c.StatusOn 3) (Some "200") "next stream served"
        Expect.equal dispatched.Value 1 "only the second request reached the web part")

    testCase "a declared content-length larger than maxContentLength gets 413 at once" <| fun _ ->
      withServer 10 100 200 1000 ok (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "POST" "/" [ "content-length", "1000000" ] false
        Expect.equal (c.StatusOn 1) (Some "413") "413 before any DATA")

    testCase "reset streams still count against maxConcurrentStreams while their handler runs" <| fun _ ->
      use release = new Threading.ManualResetEventSlim(false)
      use running = new Threading.CountdownEvent(2)
      // Blocks without looking at its cancellation token, so a reset cannot
      // stop it.
      let blocking : WebPart = fun ctx -> async {
        running.Signal() |> ignore
        release.Wait(TimeSpan.FromSeconds 10.) |> ignore
        return! ok ctx }
      withServer 1000 2 200 1000 blocking (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "GET" "/" [] true
        c.Request 3 "GET" "/" [] true
        Expect.isTrue (running.Wait(TimeSpan.FromSeconds 5.)) "both handlers running"
        c.RstStream 1
        c.RstStream 3
        c.Request 5 "GET" "/" [] true
        let refused = c.ResetOn 5
        release.Set()
        Expect.equal refused (Some refusedStream) "third stream refused while two handlers run")

    testCase "closed streams are pruned, so sequential requests never hit the stream limit" <| fun _ ->
      withServer 1000 2 200 1000 ok (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        for i in 0 .. 19 do
          let sid = 2 * i + 1
          c.Request sid "GET" "/" [] true
          Expect.equal (c.StatusOn sid) (Some "200") (sprintf "request %d served" i))

    testCase "HEADERS on a closed (pruned) stream is a STREAM_CLOSED connection error" <| fun _ ->
      withServer 1000 100 200 1000 ok (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "POST" "/" [] false
        c.RstStream 1
        c.Request 1 "GET" "/" [] true
        Expect.equal (c.GoAway()) (Some 5u) "GOAWAY(STREAM_CLOSED)")

    testCase "too many stream resets close the connection with ENHANCE_YOUR_CALM" <| fun _ ->
      withServer 1000 100 5 1000 ok (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        for i in 0 .. 5 do
          let sid = 2 * i + 1
          c.Request sid "POST" "/" [] false
          c.RstStream sid
        Expect.equal (c.GoAway()) (Some enhanceYourCalm) "GOAWAY(ENHANCE_YOUR_CALM)")

    testCase "a PING flood closes the connection with ENHANCE_YOUR_CALM" <| fun _ ->
      withServer 1000 100 200 10 ok (fun port ->
        use c = new H2RawClient(port)
        for _ in 0 .. 20 do c.Send 6uy 0uy 0 (Array.zeroCreate 8)
        Expect.equal (c.GoAway()) (Some enhanceYourCalm) "GOAWAY(ENHANCE_YOUR_CALM)")

    testCase "endless empty CONTINUATION frames close the connection with ENHANCE_YOUR_CALM" <| fun _ ->
      withServer 1000 100 200 10 ok (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        let block = encodeHpackHeaderBlock (newDynamicTableForEncoding 4096) [ ":method", "GET" ]
        c.Send 1uy 0uy 1 block
        for _ in 0 .. 20 do c.Send 9uy 0uy 1 [||]
        Expect.equal (c.GoAway()) (Some enhanceYourCalm) "GOAWAY(ENHANCE_YOUR_CALM)")

    testCase "padding counts against the receive windows and is given back" <| fun _ ->
      withServer 1000000 100 200 1000 ok (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "POST" "/" [] false
        // Two full-size PADDED frames: 1 Pad Length octet, 16128 octets of
        // data, 255 of padding. All 16384 octets of each count (RFC 9113
        // §6.9.1), so the windows are down to half after the second.
        let padded = Array.concat [ [| 255uy |]; Array.zeroCreate 16128; Array.zeroCreate 255 ]
        c.Send 0uy 0x8uy 1 padded
        c.Send 0uy 0x8uy 1 padded
        Expect.equal (c.WindowUpdateOn 0) (Some 32768) "connection window credited in full"
        Expect.equal (c.WindowUpdateOn 1) (Some 32768) "stream window credited in full"
        c.Send 0uy 1uy 1 [||]
        Expect.equal (c.StatusOn 1) (Some "200") "request served")

    testCase "DATA the server discards still gives back the connection window" <| fun _ ->
      withServer 10 100 200 1000 ok (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "POST" "/" [] false
        // The first frame is over maxContentLength (413), the second arrives
        // after the refusal; both are dropped but both used the window.
        c.Send 0uy 0uy 1 (Array.zeroCreate 16384)
        c.Send 0uy 0uy 1 (Array.zeroCreate 16384)
        Expect.equal (c.WindowUpdateOn 0) (Some 32768) "connection window credited for both frames"
        c.Request 3 "GET" "/" [] true
        Expect.equal (c.StatusOn 3) (Some "200") "connection still usable")

    testCase "a handler is cancelled when the client resets its stream" <| fun _ ->
      use started = new Threading.ManualResetEventSlim(false)
      use cancelled = new Threading.ManualResetEventSlim(false)
      let app : WebPart = fun ctx ->
        if ctx.request.path = "/slow" then async {
          use! _ = Async.OnCancel(fun () -> cancelled.Set())
          started.Set()
          do! Async.Sleep 10000
          return! ok ctx }
        else ok ctx
      withServer 1000 100 200 1000 app (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "GET" "/slow" [] true
        Expect.isTrue (started.Wait(TimeSpan.FromSeconds 5.)) "handler started"
        c.RstStream 1
        Expect.isTrue (cancelled.Wait(TimeSpan.FromSeconds 5.)) "handler cancelled"
        c.Request 3 "GET" "/" [] true
        Expect.equal (c.StatusOn 3) (Some "200") "connection still usable")

    testCase "running handlers are cancelled when the connection closes" <| fun _ ->
      use started = new Threading.ManualResetEventSlim(false)
      use cancelled = new Threading.ManualResetEventSlim(false)
      let app : WebPart = fun ctx -> async {
        use! _ = Async.OnCancel(fun () -> cancelled.Set())
        started.Set()
        do! Async.Sleep 10000
        return! ok ctx }
      withServer 1000 100 200 1000 app (fun port ->
        let c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "GET" "/" [] true
        Expect.isTrue (started.Wait(TimeSpan.FromSeconds 5.)) "handler started"
        (c :> IDisposable).Dispose()
        Expect.isTrue (cancelled.Wait(TimeSpan.FromSeconds 5.)) "handler cancelled")

    testCase "a request header value with CR LF is malformed" <| fun _ ->
      withServer 1000 100 200 1000 ok (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "GET" "/" [ "x-note", "a\r\nx-injected: 1" ] true
        Expect.equal (c.ResetOn 1) (Some protocolError) "RST_STREAM(PROTOCOL_ERROR)")

    testCase "a response header value with CR LF is replaced by a 500" <| fun _ ->
      withServer 1000 100 200 1000 (Writers.setHeader "x-note" "a\r\nx-injected: 1" >=> ok) (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "GET" "/" [] true
        Expect.equal (c.StatusOn 1) (Some "500") "500 instead of the invalid response")
  ]

[<Tests>]
let http2CorrectnessTests (_ : SuaveConfig) =
  let freePort () =
    let l = new System.Net.Sockets.TcpListener(System.Net.IPAddress.Loopback, 0)
    l.Start()
    let port = (l.LocalEndpoint :?> System.Net.IPEndPoint).Port
    l.Stop()
    port

  let withServer (app: WebPart) (body: int -> unit) =
    let port = freePort ()
    let cts = new System.Threading.CancellationTokenSource()
    let cfg =
      { defaultConfig with
          bindings = [ HttpBinding.create HTTP System.Net.IPAddress.Loopback (uint16 port) ]
          hideStartupMessage = true
          cancellationToken = cts.Token }
    let ready, serverTask = Web.startWebServerAsync cfg app
    try
      ready |> Async.RunSynchronously |> ignore
      body port
    finally
      cts.Cancel()
      try serverTask.Wait(TimeSpan.FromSeconds 5.0) |> ignore with _ -> ()

  /// The response on `streamId`: the frames of its header block (HEADERS then
  /// any CONTINUATION), and its DATA, until END_STREAM.
  let readResponse (c: H2RawClient) (streamId: int) =
    let headerFrames = ResizeArray<byte * byte[]>()
    let body = new MemoryStream()
    let mutable headersFlags = 0uy
    let mutable ended = false
    while not ended do
      match c.Read() with
      | None -> ended <- true
      | Some (t, flags, sid, p) when sid = streamId ->
        match t with
        | 1uy ->
          headersFlags <- flags
          headerFrames.Add((t, p))
          if flags &&& 1uy = 1uy then ended <- true
        | 9uy -> headerFrames.Add((t, p))
        | 0uy ->
          body.Write(p, 0, p.Length)
          if flags &&& 1uy = 1uy then ended <- true
        | 3uy -> ended <- true
        | _ -> ()
      | Some _ -> ()
    let block = headerFrames |> Seq.collect snd |> Array.ofSeq
    let headers = Hpack.decodeHeader (newDynamicTableForDecoding 4096 4096) block
    headerFrames, headersFlags, headers, body.ToArray()

  testSequenced <| testList "Http2 correctness" [
    testCase "the HPACK decoder evicts entries to stay within its size" <| fun _ ->
      let enc = newDynamicTableForEncoding 4096
      let dec = newDynamicTableForDecoding 4096 4096
      for i in 0 .. 199 do
        let headers = [ sprintf "x-header-%d" i, String('v', 40) ]
        let decoded = Hpack.decodeHeader dec (encodeHpackHeaderBlock enc headers)
        Expect.equal decoded headers (sprintf "block %d decodes" i)
      Expect.isLessThanOrEqual dec.dynamicTableSize 4096 "table within its size"
      Expect.isLessThanOrEqual dec.numOfEntries dec.maxNumOfEntries "within its slots"

    testCase "a dynamic table size update is applied" <| fun _ ->
      let enc = newDynamicTableForEncoding 4096
      let dec = newDynamicTableForDecoding 4096 4096
      Hpack.decodeHeader dec (encodeHpackHeaderBlock enc [ "x-a", "1" ]) |> ignore
      Expect.equal dec.numOfEntries 1 "one entry"
      // 0x20: a size update to 0, then an indexed :method GET (0x82).
      let decoded = Hpack.decodeHeader dec [| 0x20uy; 0x82uy |]
      Expect.equal decoded [ ":method", "GET" ] "block decodes"
      Expect.equal dec.numOfEntries 0 "table emptied"
      Expect.equal dec.maxDynamicTableSize 0 "new maximum"

    testCase "a Huffman-coded header longer than 4 KiB decodes" <| fun _ ->
      let value = String('a', 10000)
      let enc = newDynamicTableForEncoding 4096
      let block = Hpack.encodeHeader { algorithm = Naive; useHuffman = true } 65536 enc [ "cookie", value ]
      let decoded = Hpack.decodeHeaderBounded (newDynamicTableForDecoding 4096 4096) (Some 65536) block
      Expect.equal decoded [ "cookie", value ] "decoded"

    testCase "a SETTINGS frame updates only the settings it lists" <| fun _ ->
      let current = { defaultSetting with maxFrameSize = 32768; initialWindowSize = 1000 }
      let payload = [| 0uy; 4uy; 0uy; 0uy; 0x10uy; 0uy |] // INITIAL_WINDOW_SIZE = 4096
      let updated = applySettingsPayload current payload
      Expect.equal updated.initialWindowSize 4096 "listed setting changed"
      Expect.equal updated.maxFrameSize 32768 "other settings kept"

    testCase "padding as long as the payload is a PROTOCOL_ERROR" <| fun _ ->
      withServer (Successful.OK "ok") (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "POST" "/" [] false
        c.Send 0uy 0x8uy 1 [| 5uy; 1uy |]
        Expect.equal (c.GoAway()) (Some 1u) "GOAWAY(PROTOCOL_ERROR), not INTERNAL_ERROR")

    testCase "a HEADERS frame too short for its priority block is a PROTOCOL_ERROR" <| fun _ ->
      withServer (Successful.OK "ok") (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Send 1uy 0x25uy 1 [| 0uy; 0uy |]
        Expect.equal (c.GoAway()) (Some 1u) "GOAWAY(PROTOCOL_ERROR)")

    testCase "a GOAWAY shorter than 8 bytes is a FRAME_SIZE_ERROR" <| fun _ ->
      withServer (Successful.OK "ok") (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Send 7uy 0uy 0 [| 0uy; 0uy; 0uy; 0uy |]
        Expect.equal (c.GoAway()) (Some 6u) "GOAWAY(FRAME_SIZE_ERROR)")

    testCase "a header block larger than the frame size is split into CONTINUATION frames" <| fun _ ->
      let big = String('a', 40000)
      withServer (Writers.setHeader "x-big" big >=> Successful.OK "ok") (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "GET" "/" [] true
        let frames, _, headers, body = readResponse c 1
        Expect.isGreaterThan frames.Count 1 "several frames"
        Expect.equal (fst frames.[0]) 1uy "HEADERS first"
        Expect.isTrue (frames |> Seq.skip 1 |> Seq.forall (fun (t, _) -> t = 9uy)) "then CONTINUATION"
        Expect.isTrue (frames |> Seq.forall (fun (_, p) -> p.Length <= 16384)) "each within 16 KiB"
        Expect.equal (headers |> List.tryFind (fun (n, _) -> n = "x-big") |> Option.map snd) (Some big) "the header arrives whole"
        Expect.equal (Text.Encoding.UTF8.GetString body) "ok" "and the body")

    testCase "a response to HEAD has no body" <| fun _ ->
      withServer (Successful.OK "a body that must not be sent") (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "HEAD" "/" [] true
        let _, flags, headers, body = readResponse c 1
        Expect.equal (headers |> List.tryFind (fun (n, _) -> n = ":status") |> Option.map snd) (Some "200") "200"
        Expect.equal (flags &&& 1uy) 1uy "END_STREAM on the HEADERS frame"
        Expect.equal body.Length 0 "no DATA")

    testCase "a multipart/form-data body is parsed into fields and files" <| fun _ ->
      let app : WebPart =
        request (fun r ->
          let fields = r.multiPartFields |> Seq.map (fun (k, v) -> k + "=" + v) |> String.concat ","
          let files =
            r.files |> Seq.map (fun f -> sprintf "%s:%s:%s" f.fieldName f.fileName (File.ReadAllText f.tempFilePath))
            |> String.concat ","
          Successful.OK (fields + "|" + files))
      let multipart =
        String.concat "\r\n"
          [ "--XyZ"
            "Content-Disposition: form-data; name=\"title\""
            ""
            "hello"
            "--XyZ"
            "Content-Disposition: form-data; name=\"doc\"; filename=\"a.txt\""
            "Content-Type: text/plain"
            ""
            "file contents"
            "--XyZ--"
            "" ]
        |> Text.Encoding.UTF8.GetBytes
      withServer app (fun port ->
        use c = new H2RawClient(port)
        c.Send 4uy 0uy 0 [||]
        c.Request 1 "POST" "/" [ "content-type", "multipart/form-data; boundary=XyZ" ] false
        c.Send 0uy 1uy 1 multipart
        let _, _, headers, body = readResponse c 1
        Expect.equal (headers |> List.tryFind (fun (n, _) -> n = ":status") |> Option.map snd) (Some "200") "200"
        Expect.equal (Text.Encoding.UTF8.GetString body) "title=hello|doc:a.txt:file contents" "fields and files")
  ]