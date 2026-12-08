namespace Suave

/// HPACK compression format (largely coppied from Haskell's HTTP2 package)
module Hpack =

  open System
  open System.Collections.Generic

  let defaultDynamicTableSize = 4096

  /// Raised by the HPACK decoder when a literal header field name on the
  /// wire contains an uppercase ASCII byte (0x41..0x5A). RFC 7540 §8.1.2
  /// requires all HTTP/2 header field names to be lowercase prior to
  /// encoding; a request that violates this MUST be treated as malformed
  /// (a stream-level PROTOCOL_ERROR). The HPACK layer surfaces it as a
  /// distinct exception so the HTTP/2 layer can distinguish it from a
  /// generic compression error and respond with RST_STREAM rather than
  /// GOAWAY(COMPRESSION_ERROR).
  exception HpackHeaderNameUppercaseException of string

  /// Raised by the HPACK decoder when the cumulative decoded header-list size
  /// of a single header block exceeds the limit advertised via
  /// SETTINGS_MAX_HEADER_LIST_SIZE (RFC 7540 §6.5.2) and computed per RFC 7541
  /// §4.1 (`name.Length + value.Length + 32` for every entry). This is the
  /// primary defence against the "HPACK bomb" amplification attack where a
  /// handful of bytes on the wire (e.g. repeated indexed-header references
  /// into a populated dynamic table) expand to many megabytes of allocated
  /// header strings on the server. The HTTP/2 layer catches this and tears
  /// the connection down with GOAWAY(ENHANCE_YOUR_CALM); a stream-level
  /// reset is not safe because the dynamic table may already be in a
  /// partially-updated state by the time the limit trips.
  /// The carried `int` is the decoded size at the point the limit tripped.
  exception HpackHeaderListTooLargeException of int

  type HeaderName = string

  type HeaderValue = string

  type Header = HeaderName * HeaderValue

  type HeaderList = Header list

  type CompressionAlgorithm = Naive | Static | Linear

  type EncodeStrategy = {
    algorithm : CompressionAlgorithm;
    useHuffman : bool
    }

  let defaultEncodeStrategy = { algorithm = Linear; useHuffman = false }

  type Index = int

  type DecodeError = 
    | IndexOverrun of Index // ^ Index is out of range
    | EosInTheMiddle // ^ Eos appears in the middle of huffman string
    | IllegalEos // ^ Non-eos appears in the end of huffman string
    | TooLongEos // ^ Eos of huffman string is more than 7 bits
    | EmptyEncodedString // ^ Encoded string has no length
    | TooSmallTableSize // ^ A peer set the dynamic table size less than 32
    | TooLargeTableSize // ^ A peer tried to change the dynamic table size over the limit
    | IllegalTableSizeUpdate // ^ Table size update at the non-beginning
    | HeaderBlockTruncated
    | IllegalHeaderName

  type Token = {
    index : int
    shouldIndex : bool // should be indexed in HPACK
    isPseudo : bool
    tokenKey : string  // case-insensitive header key 
    }

  let tokenFoldedKey (token : Token) =
    token.tokenKey.ToLowerInvariant()

  type Entry =  {
    size : int
    token : Token
    headerValue : HeaderValue
    }

  let headerSizeMagicNumber = 32

  let headerSize' (t : Token) (v : HeaderValue) = 
    t.tokenKey.ToLowerInvariant().Length +
    + v.Length
    + headerSizeMagicNumber

  let toEntryToken t v = { size = (headerSize' t v); token = t; headerValue = v }

  type HIndex = SIndex of int | DIndex of int

  type ValueMap = Dictionary<HeaderValue, HIndex>

  type KeyValue = KeyValue of HeaderName * HeaderValue

  type OtherRevIndex = Dictionary<KeyValue, HIndex>

  type DynamicRevIndex = ValueMap array

  type RevIndex = RevIndex of DynamicRevIndex * OtherRevIndex

  open Suave.Huffman

  type ReadBuffer = IO.MemoryStream

  type HuffmanDecoding = IO.MemoryStream -> int -> byte []

  type CodeInfo =
    | EncodeInfo of (RevIndex * (int option))
    | DecodeInfo of (HuffmanDecoding * int)

  type Table = Entry array

  type DynamicTable (codeInfo: CodeInfo, circularTable: Table,offset, numOfEntries, maxNumOfEntries, dynamicTableSize, maxDynamicTableSize) =
    member val codeInfo = codeInfo
    member val circularTable = circularTable
    member val offset = offset with get,set
    member val numOfEntries  = numOfEntries with get,set
    member val maxNumOfEntries  = maxNumOfEntries with get,set
    member val dynamicTableSize = dynamicTableSize with get,set
    /// The table's current maximum size in octets (RFC 7541 §4.2): entries
    /// are evicted, oldest first, to keep `dynamicTableSize` within it.
    member val maxDynamicTableSize : int = maxDynamicTableSize with get,set

  let staticHeaderList : HeaderList = [
    (":authority", "")
    (":method", "GET")
    (":method", "POST")
    (":path", "/")
    (":path", "/index.html")
    (":scheme", "http")
    (":scheme", "https")
    (":status", "200")
    (":status", "204")
    (":status", "206")
    (":status", "304")
    (":status", "400")
    (":status", "404")
    (":status", "500")
    ("accept-charset", "")
    ("accept-encoding", "gzip, deflate")
    ("accept-language", "")
    ("accept-ranges", "")
    ("accept", "")
    ("access-control-allow-origin", "")
    ("age", "")
    ("allow", "")
    ("authorization", "")
    ("cache-control", "")
    ("content-disposition", "")
    ("content-encoding", "")
    ("content-language", "")
    ("content-length", "")
    ("content-location", "")
    ("content-range", "")
    ("content-type", "")
    ("cookie", "")
    ("date", "")
    ("etag", "")
    ("expect", "")
    ("expires", "")
    ("from", "")
    ("host", "")
    ("if-match", "")
    ("if-modified-since", "")
    ("if-none-match", "")
    ("if-range", "")
    ("if-unmodified-since", "")
    ("last-modified", "")
    ("link", "")
    ("location", "")
    ("max-forwards", "")
    ("proxy-authenticate", "")
    ("proxy-authorization", "")
    ("range", "")
    ("referer", "")
    ("refresh", "")
    ("retry-after", "")
    ("server", "")
    ("set-cookie", "")
    ("strict-transport-security", "")
    ("transfer-encoding", "")
    ("user-agent", "")
    ("vary", "")
    ("via", "")
    ("www-authenticate", "") ]

  let staticHeaderArray = List.toArray staticHeaderList

  let staticTableSize = staticHeaderArray.Length

  [<AbstractClass; Sealed>]
  type StaticTable() =
    static member get index = staticHeaderArray.[index]

  let toStaticEntry (idx:int) = StaticTable.get (idx - 1)

  // Circular-buffer modular arithmetic for the dynamic table index space.
  // RFC 7541 §2.3.2 — the dynamic table is addressed as a ring buffer keyed
  // by a moving `offset`. The wrap must use modulo, not integer division;
  // the previous `(x + maxN) / maxN` formulation collapsed every index to
  // 0 or 1, which corrupted both insertion (newer entries overwrote the
  // tail) and indexed-lookup (the second request on a connection that
  // referenced a dynamic entry resolved to a dummy slot, producing
  // RST_STREAM(PROTOCOL_ERROR) at the HTTP/2 layer once the bogus pseudo-
  // header tripped validation). Adding `maxN` before the modulus keeps the
  // result non-negative for the `offset - 1` decrement performed by
  // `insertEntry`; for all other call sites `x` is already non-negative.
  let adj maxN x =
    if maxN = 0 then failwith "Too small table size."
    else
      ((x % maxN) + maxN) % maxN

  let headerSize (kv : Header) = (fst kv).Length + (snd kv).Length + headerSizeMagicNumber

  let mkToken index shouldIndex isPseudo tokenKey =
    { index = index; shouldIndex = shouldIndex; isPseudo = isPseudo; tokenKey = tokenKey }

  let tokenAuthority                = mkToken 0  true  true ":authority"
  let tokenMethod                   = mkToken 1  true  true ":method"
  let tokenPath                     = mkToken 2 false  true ":path"
  let tokenScheme                   = mkToken 3  true  true ":scheme"
  let tokenStatus                   = mkToken 4  true  true ":status"
  let tokenAcceptCharset            = mkToken 5  true  false "Accept-Charset"
  let tokenAcceptEncoding           = mkToken 6  true  false "Accept-Encoding"
  let tokenAcceptLanguage           = mkToken 7  true  false "Accept-Language"
  let tokenAcceptRanges             = mkToken 8  true  false "Accept-Ranges"
  let tokenAccept                   = mkToken 9  true  false "Accept"
  let tokenAccessControlAllowOrigin = mkToken 10  true false "Access-Control-Allow-Origin"
  let tokenAge                      = mkToken 11  true false "Age"
  let tokenAllow                    = mkToken 12  true false "Allow"
  let tokenAuthorization            = mkToken 13  true false "Authorization"
  let tokenCacheControl             = mkToken 14  true false "Cache-Control"
  let tokenContentDisposition       = mkToken 15  true false "Content-Disposition"
  let tokenContentEncoding          = mkToken 16  true false "Content-Encoding"
  let tokenContentLanguage          = mkToken 17  true false "Content-Language"
  let tokenContentLength            = mkToken 18 false false "Content-Length"
  let tokenContentLocation          = mkToken 19 false false "Content-Location"
  let tokenContentRange             = mkToken 20  true false "Content-Range"
  let tokenContentType              = mkToken 21  true false "Content-Type"
  let tokenCookie                   = mkToken 22  true false "Cookie"
  let tokenDate                     = mkToken 23  true false "Date"
  let tokenEtag                     = mkToken 24 false false "Etag"
  let tokenExpect                   = mkToken 25  true false "Expect"
  let tokenExpires                  = mkToken 26  true false "Expires"
  let tokenFrom                     = mkToken 27  true false "From"
  let tokenHost                     = mkToken 28  true false "Host"
  let tokenIfMatch                  = mkToken 29  true false "If-Match"
  let tokenIfModifiedSince          = mkToken 30  true false "If-Modified-Since"
  let tokenIfNoneMatch              = mkToken 31  true false "If-None-Match"
  let tokenIfRange                  = mkToken 32  true false "If-Range"
  let tokenIfUnmodifiedSince        = mkToken 33  true false "If-Unmodified-Since"
  let tokenLastModified             = mkToken 34  true false "Last-Modified"
  let tokenLink                     = mkToken 35  true false "Link"
  let tokenLocation                 = mkToken 36  true false "Location"
  let tokenMaxForwards              = mkToken 37  true false "Max-Forwards"
  let tokenProxyAuthenticate        = mkToken 38  true false "Proxy-Authenticate"
  let tokenProxyAuthorization       = mkToken 39  true false "Proxy-Authorization"
  let tokenRange                    = mkToken 40  true false "Range"
  let tokenReferer                  = mkToken 41  true false "Referer"
  let tokenRefresh                  = mkToken 42  true false "Refresh"
  let tokenRetryAfter               = mkToken 43  true false "Retry-After"
  let tokenServer                   = mkToken 44  true false "Server"
  let tokenSetCookie                = mkToken 45 false false "Set-Cookie"
  let tokenStrictTransportSecurity  = mkToken 46  true false "Strict-Transport-Security"
  let tokenTransferEncoding         = mkToken 47  true false "Transfer-Encoding"
  let tokenUserAgent                = mkToken 48  true false "User-Agent"
  let tokenVary                     = mkToken 49  true false "Vary"
  let tokenVia                      = mkToken 50  true false "Via"
  let tokenWwwAuthenticate          = mkToken 51  true false "Www-Authenticate"
  // Not defined in the static table.
  let tokenConnection               = mkToken 52 false false "Connection"
  // Not defined in the static table.
  let tokenTE                       = mkToken 53 false false "TE"
  // A place holder to hold header keys not defined in the static table.
  let tokenMax                      = mkToken 54  true false "for other tokens"

  let maxStaticTokenIndex = 51
  let maxTokenIndex = 54
  let minTokenIx = 0

  let isStaticToken (token:Token) = token.index <= maxStaticTokenIndex

  let mkTokenMax (str:string) =
    let flag =
      if str.Length = 0 then false
      else
        if str.[0] = ':' then true
        else false
    mkToken maxTokenIndex true flag str

  let toToken (str: HeaderValue) : Token =
    let lc = str.ToLowerInvariant()
    let len = lc.Length
    if len <= 0 then
      failwith "Empty header value"
    let last = Convert.ToByte (lc.[ len - 1])
    match len with
    | 2 ->
      if lc = "te" then tokenTE else mkTokenMax lc
    | 3 ->
      match last with
      | 97uy  when lc = "via" -> tokenVia
      | 101uy when lc = "age" -> tokenAge
      | _                     -> mkTokenMax lc
    | 4 -> 
      match last with
      | 101uy when lc = "date" -> tokenDate
      | 103uy when lc = "etag" -> tokenEtag
      | 107uy when lc = "link" -> tokenLink
      | 109uy when lc = "from" -> tokenFrom
      | 116uy when lc = "host" -> tokenHost
      | 121uy when lc = "vary" -> tokenVary
      | _                      -> mkTokenMax lc
    | 5 ->
      match last with
      | 101uy when lc = "range" -> tokenRange
      | 104uy when lc = ":path" -> tokenPath
      | 119uy when lc = "allow" -> tokenAllow
      | _                       -> mkTokenMax lc
    | 6 ->
      match last with
      | 101uy when lc = "cookie" -> tokenCookie
      | 114uy when lc = "server" -> tokenServer
      | 116uy when lc = "expect" -> tokenExpect
      | 116uy when lc = "accept" -> tokenAccept
      | _                        -> mkTokenMax lc
    | 7 ->
      match last with
      | 100uy when lc = ":method" -> tokenMethod
      | 101uy when lc = ":scheme" -> tokenScheme
      | 104uy when lc = "refresh" -> tokenRefresh
      | 114uy when lc = "referer" -> tokenReferer
      | 115uy when lc = "expires" -> tokenExpires
      | 115uy when lc = ":status" -> tokenStatus
      | _                         -> mkTokenMax lc
    | 8 ->
      match last with
      | 101uy when lc = "if-range" -> tokenIfRange
      | 104uy when lc = "if-match" -> tokenIfMatch
      | 110uy when lc = "location" -> tokenLocation
      | _                          -> mkTokenMax lc
    | 10 ->
      match last with
      | 101uy when lc = "set-cookie" -> tokenSetCookie
      | 110uy when lc = "connection" -> tokenConnection
      | 116uy when lc = "user-agent" -> tokenUserAgent
      | 121uy when lc = ":authority" -> tokenAuthority
      | _                            -> mkTokenMax lc
    | 11 ->
      match last with
      | 114uy when lc = "retry-after" -> tokenRetryAfter
      | _                             -> mkTokenMax lc
    | 12 ->
      match last with
      | 101uy when lc = "content-type" -> tokenContentType
      | 115uy when lc = "max-forwards" -> tokenMaxForwards
      | _                              -> mkTokenMax lc
    | 13 ->
      match last with
      | 100uy when lc = "last-modified" -> tokenLastModified
      | 101uy when lc = "content-range" -> tokenContentRange
      | 104uy when lc = "if-none-match" -> tokenIfNoneMatch
      | 108uy when lc = "cache-control" -> tokenCacheControl
      | 110uy when lc = "authorization" -> tokenAuthorization
      | 115uy when lc = "accept-ranges" -> tokenAcceptRanges
      | _                               -> mkTokenMax lc
    | 14 ->
      match last with
      | 104uy when lc = "content-length" -> tokenContentLength
      | 116uy when lc = "accept-charset" -> tokenAcceptCharset
      | _                                -> mkTokenMax lc
    | 15 ->
      match last with
      | 101uy when lc = "accept-language" -> tokenAcceptLanguage
      | 103uy when lc = "accept-encoding" -> tokenAcceptEncoding
      | _                                 -> mkTokenMax lc
    | 16 ->
      match last with
      | 101uy when lc = "content-language" -> tokenContentLanguage
      | 101uy when lc = "www-authenticate" -> tokenWwwAuthenticate
      | 103uy when lc = "content-encoding" -> tokenContentEncoding
      | 110uy when lc = "content-location" -> tokenContentLocation
      | _                                  -> mkTokenMax lc
    | 17 ->
      match last with
      | 101uy when lc = "if-modified-since" -> tokenIfModifiedSince
      | 103uy when lc = "transfer-encoding" -> tokenTransferEncoding
      | _                                   -> mkTokenMax lc
    | 18 ->
      match last with
      | 101uy when lc = "proxy-authenticate" -> tokenProxyAuthenticate
      | _                                    -> mkTokenMax lc
    | 19 ->
      match last with
      | 101uy when lc = "if-unmodified-since" -> tokenIfUnmodifiedSince
      | 110uy when lc = "proxy-authorization" -> tokenProxyAuthorization
      | 110uy when lc = "content-disposition" -> tokenContentDisposition
      | _                                     -> mkTokenMax lc
    | 25 ->
      match last with
      | 121uy when lc = "strict-transport-security" -> tokenStrictTransportSecurity
      | _                                           -> mkTokenMax lc
    | 27 ->
      match last with
      | 110uy when lc = "access-control-allow-origin" -> tokenAccessControlAllowOrigin
      | _                                             -> mkTokenMax lc
    | _  -> mkTokenMax lc

  type TokenHeader = Token * HeaderValue

  type TokenHeaderList = TokenHeader list

  let toEntry (kv:Header) : Entry =
    {size = headerSize kv;token = toToken (fst kv); headerValue = (snd kv)}

  let toDynamicEntry (dyntbl:DynamicTable) (idx:int) =
    let maxN = dyntbl.maxNumOfEntries
    let off = dyntbl.offset
    let dix = adj maxN (idx + off - staticTableSize)
    dyntbl.circularTable.[dix]

  let toIndexedEntry (dyntbl:DynamicTable) (idx:int) =
    // RFC 7541 §2.3.3 — the index address space is the union of the static
    // (1..staticTableSize) and dynamic (staticTableSize+1..staticTableSize+numOfEntries)
    // tables. Index 0 is reserved and MUST be treated as a decoding error, as
    // MUST any index that exceeds the populated portion of the dynamic table.
    // Previously the dynamic branch was unbounded and silently returned a stale
    // entry from the circular buffer (often an empty-name/empty-value default),
    // which manifested at the HTTP/2 layer as serving a request whose header
    // block contained a bogus indexed reference instead of a connection-level
    // GOAWAY(COMPRESSION_ERROR).
    if idx <= 0 then failwith "Index overrun."
    elif idx <= staticTableSize then toStaticEntry idx |> toEntry
    elif idx <= staticTableSize + dyntbl.numOfEntries then toDynamicEntry dyntbl idx
    else failwith "Index overrun."

  /// encode index

(*
if I < 2^N - 1, encode I on N bits
   else
       encode (2^N - 1) on N bits
       I = I - (2^N - 1)
       while I >= 128
            encode (I % 128 + 128) on 8 bits
            I = I / 128
       encode I on 8 bits
*)

  let powerArray = [| 1uy; 3uy; 7uy; 15uy; 31uy; 63uy; 127uy; 255uy |]

  open System.IO

  type Setter = byte -> byte

  let encodeInteger (wbuf : MemoryStream) (set : Setter) (n: int) (i: int) =
    // RFC 7541 §5.1 — N-bit prefix integer encoding. The "all-ones" sentinel
    // for an N-bit prefix is 2^N - 1, which lives at `powerArray.[n - 1]`
    // (powerArray is offset by one: powerArray.[k] = 2^(k+1) - 1). The
    // overflow predicate compares the VALUE (`i`) to the sentinel — earlier
    // code compared the bit width (`n`) which always took the short branch
    // and corrupted any index that did not fit in the prefix (e.g. static-
    // table index 28 = `content-length` under a 4-bit prefix).
    let p = powerArray.[n - 1]
    if i < (int p) then
      wbuf.WriteByte (set (byte i))
    else
      wbuf.WriteByte (set  p)
      let rec encode' (j: int) =
        if j < int 128uy then
          wbuf.WriteByte (byte j)
        else
          let q = j >>> 7
          let r = byte (j &&& 0x7f)

          wbuf.WriteByte( r + 128uy)
          encode' q
      encode' (i - (int p))

  open System.Text

  let copyByteString (wbuf : MemoryStream) (str : string) =
    let bytes = Encoding.UTF8.GetBytes(str)
    wbuf.Write(bytes,0,bytes.Length)

  let naiveAlgorithm fe (t:Token) v = fe (t.tokenKey.ToLower()) v

  type StaticEntry = StaticEntry of HIndex * ValueMap option

  let lookupOtherRevIndex (k,v) (ref: OtherRevIndex) fa' fc' =
    match ref.TryGetValue (KeyValue (k,v)) with
    | true, i    -> fa' i
    | false, _   -> fc'

  let toEnt (k : HeaderValue, xs) = 
    let token = (toToken k)
    let m =
      match xs with
      | [] -> failwith "staticRevIndex"
      | ["",i] -> StaticEntry (i, None)
      | (_,i):: _ ->
        let map = new Dictionary<_,_>()
        List.iter (fun (x,y) -> map.Add(x,y)) xs
        StaticEntry (i,Some map)
    token.index , m

  let span p = 
    let rec loop k = function
    | x :: xs' when p x ->
        let f (ys, zs) = x :: ys, zs
        loop (f >> k) xs'
    | xs -> k ([], xs)
    loop id

  let groupBy eq = 
    let rec loop k = function
    | [] -> k []
    | x :: xs ->
        let (ys, zs) = span (eq x) xs
        let f zss = (x :: ys) :: zss
        loop (f >> k) zs
    loop id

  let staticRevIndex =
    let extract xs = (fst (List.head xs), List.map snd xs)
    let lst = List.map2 (fun (k,v) i -> (k,(v,i))) staticHeaderList (List.map SIndex [1 .. staticHeaderArray.Length])
    let groups = groupBy (fun x y -> fst x = fst y) lst
    let zs = List.map extract groups
    List.map toEnt zs

  // Index `staticRevIndex` by token index for O(1) lookup. The list form is
  // built once at module load; copying it into a Dictionary lets the encoding
  // algorithms (Static / Linear) actually invoke the appropriate emitter when
  // a header's token matches the static table.
  let staticRevIndexMap =
    let d = new Dictionary<int, StaticEntry>()
    for (i, e) in staticRevIndex do d.[i] <- e
    d

  // Locate `ix` in the static reverse index. If the entry has a value map and
  // `v` matches one of its known values, the header is fully indexed and
  // `fa'` is invoked with that HIndex. Otherwise (key match only, or no value
  // map at all) `fbd` is invoked with the key's HIndex so the caller can emit
  // a "literal header with indexed name" representation. Previously this
  // function had an empty body, which caused the Static and Linear encoding
  // strategies to silently drop every header whose token was in the static
  // table.
  let lookupStaticRevIndex (ix:int) (v:HeaderValue) fa' fbd =
    match staticRevIndexMap.TryGetValue ix with
    | true, StaticEntry (hidx, None) -> fbd hidx
    | true, StaticEntry (hidx, Some m) ->
      match m.TryGetValue v with
      | true, hidx' -> fa' hidx'
      | false, _    -> fbd hidx
    | false, _ -> ()

  let lookupDynamicStaticRevIndex (ix:int) (v:HeaderValue) (drev:DynamicRevIndex) fa' fbd' =
    let map = drev.[ix]
    match map.TryGetValue v  with
    | true , i -> fa' i
    | false, _   -> lookupStaticRevIndex ix v fa' fbd'

  let lookupRevIndex (t:Token) v fa fb fc fd (RevIndex( dyn, oth)) =
    let ent = toEntryToken t v
    if not (isStaticToken t) then
      lookupOtherRevIndex (t.tokenKey.ToLowerInvariant(),v) oth fa (fc (t.tokenKey.ToLowerInvariant()) v ent)
    elif t.shouldIndex then 
      lookupDynamicStaticRevIndex t.index v dyn fa (fb v ent)
    else
      lookupStaticRevIndex t.index v fa (fd v)

  let linearAlgorithm rev fa fb fc fd t v =
    lookupRevIndex t v fa fb fc fd rev

  let lookupRevIndex' (t:Token) v fa fd fe =
    if isStaticToken t then
      lookupStaticRevIndex t.index v fa (fd v)
    else
      fe (t.tokenKey.ToLowerInvariant()) v

  let staticAlgorithm fa fd fe (t:Token) v = lookupRevIndex' t v fa fd fe

  let set1    x = x ||| (1uy <<< 7)
  let set01   x = x ||| (1uy <<< 6)
  let set001  x = x ||| (1uy <<< 5)
  let set0001 x = x ||| (1uy <<< 4) // unused
  let set0000   = id
  let setH      = set1

  let integerLength n =
    if n <= 126 then 1
    elif n <= 254 then 2
    else 3

  let shiftLastN (wbuf : MemoryStream) gap len =

    let rec shiftLeft dst src n =
      if n > 0L then
        wbuf.Position <- src
        let b = byte(wbuf.ReadByte())
        wbuf.Position <- dst
        wbuf.WriteByte(b)
        shiftLeft (dst + 1L) (src + 1L) (n - 1L)

    let rec shiftRight dst src n =
      if n > 0L then
        wbuf.Position <- src
        let b = byte(wbuf.ReadByte())
        wbuf.Position <- dst
        wbuf.WriteByte(b)
        shiftLeft (dst - 1L) (src - 1L) (n - 1L)

    if gap <> 0 then
      if wbuf.Position + int64 gap > int64 wbuf.Capacity then
        failwith "BufferOverrun"
      let ptr = wbuf.Position + int64 gap
      let ptr' = ptr + 1L
      if gap < 0 then
        let src = ptr - len
        let dst = src + int64 gap
        shiftLeft dst src len
      else
        let src = ptr  - 1L
        let dst = ptr' - 1L
        shiftRight dst src len


  let encodeString (useHuffman : bool) (str: string) (wbuf : MemoryStream) =
    // The wire format (RFC 7541 §5.2) is:
    //   <H | length(7+)> <data...>
    // where H is the "Huffman encoded" bit. Because the length field is a
    // variable-length integer whose own size depends on the value it encodes,
    // we cannot know the prefix's width until *after* we know how many
    // bytes the data section will occupy. The previous implementation tried
    // to predict the Huffman-encoded length, write the prefix in advance, and
    // shift the data when the prediction was wrong — but the shift arithmetic
    // (and the success/fallback rewinds) were all subtly broken, producing
    // either truncated output, leading zero bytes, or content that decoded as
    // an empty string. We instead encode Huffman output into a temporary
    // buffer so we can choose the cheaper representation and write the prefix
    // with the correct width up-front.
    let raw = System.Text.Encoding.UTF8.GetBytes (str : string)
    if useHuffman then
      // Huffman never inflates the input by more than ~3x (worst symbol is
      // 30 bits = 4 bytes for a 1-byte input). 4x + EOS padding leaves
      // comfortable headroom for the encoder.
      let tmp = Array.zeroCreate<byte> (raw.Length * 4 + 8)
      let tmpBuf = new MemoryStream(tmp, 0, tmp.Length, true, true)
      let huffLen = Encoding.enc tmpBuf (new MemoryStream(raw))
      if huffLen < raw.Length then
        encodeInteger wbuf setH 7 huffLen
        wbuf.Write(tmp, 0, huffLen)
      else
        // Huffman did not shrink the payload — emit the literal form (H bit
        // clear). RFC 7541 §5.2 permits either representation regardless of
        // whether Huffman saves bytes.
        encodeInteger wbuf id 7 raw.Length
        wbuf.Write(raw, 0, raw.Length)
    else
      encodeInteger wbuf id 7 raw.Length
      wbuf.Write(raw, 0, raw.Length)

  let newName (wbuf : MemoryStream) huff (set : Setter) k v = do
    wbuf.WriteByte (set 0uy)
    encodeString huff k wbuf
    encodeString huff v wbuf

  let index (wbuf : MemoryStream) i =
    encodeInteger wbuf set1 7 i

  let indexedName wbuf huff n set v idx = do
    encodeInteger wbuf set n idx
    encodeString huff v wbuf

  let literalHeaderFieldWithoutIndexingNewName' _ wbuf huff k v =
    newName wbuf huff id k v
 
  let useHuffman  = true
  (*
  let adj max x =
    if max = 0 then failwith "dynamic table size is zero"
    else
      (x + max) % max*)

  let fromHIndexToIndex (dyntbl : DynamicTable) = function
    | SIndex index -> index
    | DIndex index -> (adj dyntbl.maxNumOfEntries (index - dyntbl.offset)) + staticTableSize

  let indexedHeaderField dyntbl wbuf _ hidx =
    fromHIndexToIndex dyntbl hidx |> index wbuf

  let deleteDynamicRevIndex (t:Token) (v:HeaderValue) (drev:DynamicRevIndex) =
    drev.[t.index].Remove v |> ignore

  let deleteOtherRevIndex (t:Token) (v:HeaderValue) (drev:OtherRevIndex) =
    drev.Remove(KeyValue (t.tokenKey,v)) |> ignore

  let deleteRevIndex (rev:RevIndex) (e:Entry) =
    let (RevIndex (dyn,other)) = rev
    if isStaticToken e.token then
      deleteDynamicRevIndex e.token e.headerValue dyn
    else
      deleteOtherRevIndex e.token e.headerValue other

  let deleteRevIndexList (es: Entry list) (rev:RevIndex) =
    List.iter (deleteRevIndex rev) es

  let removeEnd (dyntbl:DynamicTable) : Entry =
    let maxN = dyntbl.maxNumOfEntries
    let off = dyntbl.offset
    let n = dyntbl.numOfEntries
    let i = adj maxN (off + n)
    let table = dyntbl.circularTable
    let e = table.[i]
    table.[i] <- {size = 0; token= tokenMax; headerValue = ""}
    let dsize = dyntbl.dynamicTableSize
    let dsize' = dsize - e.size
    dyntbl.numOfEntries <- n - 1
    dyntbl.dynamicTableSize <- dsize'
    e

  /// Evict entries, oldest first, until the table fits its maximum size in
  /// octets (RFC 7541 §4.4). It compared the size with the number of slots,
  /// so a table was not kept within its size.
  let adjustTableSize (dyntbl:DynamicTable) : Entry list =
    let rec adjust es =
      let dsize = dyntbl.dynamicTableSize
      let maxsize = dyntbl.maxDynamicTableSize
      if dsize <= maxsize || dyntbl.numOfEntries = 0 then
        es
      else 
        let e = removeEnd dyntbl
        adjust (e::es)
    adjust []

  let insertEntry (ent : Entry) (dynbtl : DynamicTable) =
    // Evict before inserting (RFC 7541 §4.4), on both sides: the decoder must
    // drop exactly what the peer's encoder drops, or later indexed references
    // resolve to other headers. Evicting first also keeps the ring buffer
    // from overwriting its oldest slot. An entry larger than the table
    // empties it and is not kept.
    let rec evict es =
      if dynbtl.numOfEntries > 0
         && dynbtl.dynamicTableSize + ent.size > dynbtl.maxDynamicTableSize then
        evict (removeEnd dynbtl :: es)
      else es
    let es = evict []
    match dynbtl.codeInfo with
    | EncodeInfo (rev, _) -> deleteRevIndexList es rev
    | _ -> ()
    if ent.size <= dynbtl.maxDynamicTableSize then
      let i = dynbtl.offset
      dynbtl.offset <- adj dynbtl.maxNumOfEntries (dynbtl.offset - 1)
      dynbtl.circularTable.[i] <- ent
      dynbtl.numOfEntries <- dynbtl.numOfEntries + 1
      dynbtl.dynamicTableSize <- dynbtl.dynamicTableSize + ent.size

  let literalHeaderFieldWithIncrementalIndexingIndexedName dyntbl wbuf huff v ent hidx =
    fromHIndexToIndex dyntbl hidx |> indexedName wbuf huff 6 set01 v
    insertEntry ent dyntbl

  let literalHeaderFieldWithIncrementalIndexingNewName dyntbl wbuf huff k v ent =
    newName wbuf huff set01 k v
    insertEntry ent dyntbl

  let literalHeaderFieldWithoutIndexingIndexedName dyntbl wbuf huff v hidx =
    fromHIndexToIndex dyntbl hidx |> indexedName wbuf huff 4 set0000 v

  let literalHeaderFieldWithoutIndexingNewName _ wbuf huff k v =
    newName wbuf huff set0000 k v

  let getRevIndex (dynbtl : DynamicTable) : RevIndex =
    let (EncodeInfo (rev,_)) = dynbtl.codeInfo
    rev

  let encodeTokenHeader (wbuf : MemoryStream) size (strategy: EncodeStrategy) (first: bool) (dyntbl:DynamicTable) (hl:TokenHeaderList) =
    // Honor the caller's Huffman preference rather than the module-level
    // constant. Previously every emitter was hard-wired to Huffman, which
    // contradicted `defaultEncodeStrategy.useHuffman = false` and prevented
    // tests (and callers that lack a working Huffman codec) from selecting
    // the literal representation.
    let useHuffman = strategy.useHuffman
    let fa = indexedHeaderField dyntbl wbuf useHuffman
    let fb = literalHeaderFieldWithIncrementalIndexingIndexedName dyntbl wbuf useHuffman
    let fc = literalHeaderFieldWithIncrementalIndexingNewName dyntbl wbuf useHuffman
    let fd = literalHeaderFieldWithoutIndexingIndexedName dyntbl wbuf useHuffman
    let fe = literalHeaderFieldWithoutIndexingNewName dyntbl wbuf useHuffman
    let rev = getRevIndex dyntbl
    let algorithm =
      match strategy.algorithm with
      | Naive ->
        naiveAlgorithm (literalHeaderFieldWithoutIndexingNewName' dyntbl wbuf useHuffman)
      | Static ->
        staticAlgorithm fa fd fe
      | Linear ->
        linearAlgorithm rev fa fb fc fd
    let ref1 = ref wbuf.Position
    let ref2 = ref hl
    let rec loop = function
      | [] -> ()
      | (t,v)::tail ->
        algorithm t v
        ref1 := wbuf.Position
        ref2 := tail
        loop tail
    loop hl 
    !ref2,int !ref1

  let encodeHeader' (strategy : EncodeStrategy) (size : int) (dyntbl : DynamicTable) (hl : TokenHeaderList) : byte array =
    let buf = Array.zeroCreate<byte> size
    let (hl',len) = encodeTokenHeader (new MemoryStream(buf)) size strategy true dyntbl hl
    if hl' = [] then Array.sub buf 0 len
    else failwith "buffer overflow"

  let toTokenHeaderList hl = List.map (fun (a,b) -> let c = toToken a in (c,b)) hl

  // produce HPACK format
  let encodeHeader (strategy : EncodeStrategy) (size : int) (dyntbl : DynamicTable) (hl : HeaderList) : byte array =
    encodeHeader' strategy size dyntbl (toTokenHeaderList hl)

  let isTableSizeUpdate (w: byte) = w &&& (byte 0xe0) = (byte 0x20)

  let mask4 w = w &&& 15uy
  let mask5 w = w &&& 31uy
  let mask6 w = w &&& 63uy

  let isset (x:byte) i = x &&& (1uy <<< i) <> 0uy

  let decode (n:int) (w:byte) (rbuf:  MemoryStream) =
    let rec decode' m j =
      let b = rbuf.ReadByte()
      let j' = j + (b &&& 0x7f)*(pown 2 m)
      let m' = m + 7
      if isset (byte b) 7 then 
        decode' m' j' 
      else j'
    let p = powerArray.[n - 1]
    if w < p then int w
    else decode' 0 (int w)

  let isSuitableSize size (dyntbl : DynamicTable) =
    let (DecodeInfo(_,limiref)) = dyntbl.codeInfo
    // RFC 7541 §6.3 — the new maximum size MUST be less than OR equal to the
    // value advertised by the decoder via SETTINGS_HEADER_TABLE_SIZE. Using a
    // strict `<` rejected the boundary value, which is exactly what an encoder
    // sends to settle a table-size renegotiation back at the cap; this caused
    // h2spec generic/5/15 (two consecutive dynamic table size updates) to fail
    // when the second update restored the size to the advertised maximum.
    size <= limiref

  /// Apply a dynamic table size update (RFC 7541 §6.3): the new maximum,
  /// evicting entries that no longer fit. It used to be ignored.
  let renewDynamicTable size (dyntbl : DynamicTable) =
    dyntbl.maxDynamicTableSize <- size
    let evicted = adjustTableSize dyntbl
    match dyntbl.codeInfo with
    | EncodeInfo (rev, _) -> deleteRevIndexList evicted rev
    | _ -> ()
    dyntbl

  let tableSizeUpdate (dyntbl : DynamicTable) (w: Byte) (rbuf:  MemoryStream) =
    let w' = mask5 w
    let size = decode 5 w' rbuf
    if isSuitableSize size dyntbl then
      renewDynamicTable size dyntbl
    else
      failwith "TooLargeTableSize"

  let rec chkChange (dyntbl : DynamicTable) (rbuf : MemoryStream)(dec : DynamicTable -> MemoryStream -> HeaderList) : HeaderList =
    let edn = rbuf.Length
    if rbuf.Position <> int64 edn then
      let w = byte (rbuf.ReadByte())
      if isTableSizeUpdate w then
        let dyntbl = tableSizeUpdate dyntbl w rbuf
        chkChange dyntbl rbuf dec
      else
        rbuf.Position <- rbuf.Position - 1L
        dec dyntbl rbuf
    else
      failwith "Header block truncated."

  let decodeHPACK (dyntbl : DynamicTable) (inp: byte array) (dec : DynamicTable -> MemoryStream -> HeaderList) : HeaderList =
    chkChange dyntbl (new MemoryStream(inp, 0, inp.Length, true, true)) dec

  let entryTokenHeader (e:Entry) : TokenHeader =
    e.token,e.headerValue

  open Utils.BitOperations

  let indexed (dyntbl : DynamicTable) (w: byte) rbuf : TokenHeader =
    let w' = unset w 7
    // The index value of 0 is not used. It MUST be treated as a decoding error if found in an indexed header field representation.
    assert (w <> 0uy)
    let idx = decode 7 w' rbuf
    toIndexedEntry dyntbl idx |> entryTokenHeader

  let isIndexedName1 w = mask6 w <> 0uy
  let isIndexedName2 w = mask4 w <> 0uy

  let entryToken (e:Entry) = e.token

  let dropHuffman w = unset w 7
  let isHuffman w   = isset w 7

  let extractByteString (rbuf:MemoryStream) (len:int) =
    // Read `len` bytes starting at the stream's current Position and advance
    // the position past them. The previous implementation used GetBuffer() +
    // Array.sub 0 len, which (a) returned bytes from offset 0 of the underlying
    // buffer regardless of where we were reading from, and (b) failed to
    // advance Position, so the next call would re-read the very same bytes.
    // For a literal header field with a new (non-Huffman) name this manifested
    // as a decoded "Empty header value" because the second headerStuff call
    // ended up consuming the length byte of the name as the length of the
    // value.
    let out = Array.zeroCreate<byte> len
    if len > 0 then
      let read = rbuf.Read(out, 0, len)
      if read <> len then failwith "Header block truncated"
    out

  let decodeString (huff:bool) (decoder: HuffmanDecoding)  (rbuf:MemoryStream) (len:int) =
    // RFC 7541 §5.2: a string literal of length 0 is legal and consumes no
    // octets, so being positioned at the end of the buffer is not truncation.
    // Without this, any header with an empty value that lands last in a
    // header block fails to decode.
    if len = 0 then Array.empty
    // `len` is an attacker-controlled integer off the wire: a handful of
    // continuation octets (RFC 7541 §5.1) reaches ~2^31. Validate it against
    // the octets the buffer can actually supply BEFORE allocating, otherwise
    // a 12-byte header block provokes a ~2GB allocation.
    elif len < 0 || int64 len > rbuf.Length - rbuf.Position then
      failwith "Header block truncated"
    elif huff then
      decoder rbuf len
    else
      extractByteString rbuf len

  let huffmanDecoder (dyntbl : DynamicTable) = 
    let (DecodeInfo(dec,_)) = dyntbl.codeInfo
    dec

  let headerStuff (dyntbl : DynamicTable) (rbuf:MemoryStream) =
    let w = byte(rbuf.ReadByte())
    let p = dropHuffman w
    let huff = isHuffman w
    let len = decode 7 p rbuf
    decodeString huff (huffmanDecoder dyntbl) rbuf len

  let inserIndexedName (dyntbl : DynamicTable) (w: byte) rbuf n mask =
    let p = mask w
    let idx = decode n p rbuf
    let t = entryToken(toIndexedEntry dyntbl idx)
    let v = Text.Encoding.UTF8.GetString(headerStuff dyntbl rbuf)
    (t,v)

  let insertNewName (dyntbl : DynamicTable) (rbuf:MemoryStream) =
    let nameBytes = headerStuff dyntbl rbuf
    // RFC 7540 §8.1.2: HTTP/2 header field names MUST be lowercase prior
    // to encoding. Detect uppercase ASCII in the wire-form name before
    // `toToken` folds it to lowercase, so the HTTP/2 layer can fail the
    // stream with PROTOCOL_ERROR instead of accepting the malformed name.
    // Indexed names (static or dynamic table) are guaranteed lowercase by
    // construction, so the check is confined to the literal-name path.
    for b in nameBytes do
      if b >= 0x41uy && b <= 0x5Auy then
        raise (HpackHeaderNameUppercaseException
                 (Text.Encoding.UTF8.GetString nameBytes))
    let headerName = Text.Encoding.UTF8.GetString(nameBytes)
    let t = toToken headerName
    let v = Text.Encoding.UTF8.GetString(headerStuff dyntbl rbuf)
    (t,v)

  let incrementalIndexing (dyntbl : DynamicTable) (w: byte) rbuf : TokenHeader =
    let tv =
      if isIndexedName1 w then
        inserIndexedName dyntbl w rbuf 6 mask6
      else
        insertNewName dyntbl rbuf
    let e = toEntryToken (fst tv) (snd tv)
    insertEntry e dyntbl
    tv

  // RFC 7541 §6.2.2 "Literal Header Field without Indexing" (0x00 prefix) and
  // §6.2.3 "Literal Header Field Never Indexed" (0x10 prefix) share the same
  // wire format as incremental indexing minus the dynamic-table insertion;
  // they only differ in the prefix width (4 bits) used to encode an indexed
  // name. Without these the decoder rejected valid output produced by
  // `encodeHeader` via the Naive and Static strategies.
  let neverIndexing (dyntbl : DynamicTable) (w: byte) rbuf : TokenHeader =
    if isIndexedName2 w then
      inserIndexedName dyntbl w rbuf 4 mask4
    else
      insertNewName dyntbl rbuf

  let withoutIndexing (dyntbl : DynamicTable) (w: byte) rbuf : TokenHeader =
    if isIndexedName2 w then
      inserIndexedName dyntbl w rbuf 4 mask4
    else
      insertNewName dyntbl rbuf

  let toTokenHeader (dyntbl : DynamicTable) (w: byte) rbuf =
    if   isset w 7  then indexed dyntbl w rbuf
    elif isset w 6  then incrementalIndexing dyntbl w rbuf
    elif isset w 5  then failwith "Illegal table size update"
    elif isset w 4  then neverIndexing dyntbl w rbuf
    else withoutIndexing dyntbl w rbuf

  open System.Collections.Generic

  type Builder<'a> = Builder of ('a list -> 'a list)

  let prepend b = fun y -> b::y

  let ( << ) (Builder a) b  = Builder(fun x -> a (prepend b x))

  let empty = Builder id

  let run (Builder b) = b []

  let singleton x = Builder (prepend x)

  /// Decode a header block while enforcing the HPACK list-size budget.
  ///
  /// `maxListSize`:
  ///  * `None`        — unbounded (legacy behaviour, used by some tests).
  ///  * `Some bytes`  — abort with `HpackHeaderListTooLargeException` as soon
  ///                    as the cumulative `name + value + 32` (per RFC 7541
  ///                    §4.1) of every header decoded so far exceeds `bytes`.
  ///
  /// The check is performed *during* decoding so that an attacker cannot
  /// force the server to fully decode (and allocate) a multi-megabyte header
  /// list before we notice. We still pay for the headers decoded up to the
  /// trip point; the bound chosen by the caller (typically a few tens of
  /// kilobytes) keeps that worst case finite.
  let decodeSimpleBounded (dyntbl : DynamicTable) (maxListSize : int option)
                          (rbuf : MemoryStream) : HeaderList =
    let list = new List<Header>()
    let mutable cumulative = 0
    let check (name: string) (value: string) =
      match maxListSize with
      | None -> ()
      | Some cap ->
        // RFC 7541 §4.1: size = name.Length + value.Length + 32 (octets).
        cumulative <- cumulative + name.Length + value.Length + headerSizeMagicNumber
        if cumulative > cap then
          raise (HpackHeaderListTooLargeException cumulative)
    let rec go builder =
      if rbuf.Position <> rbuf.Length then
        let w = byte(rbuf.ReadByte())
        let (token,headerValue) as tv = toTokenHeader dyntbl w rbuf
        check (tokenFoldedKey token) headerValue
        let builder' = builder << tv
        go builder'
      else
        let tvs = run builder
        let kvs = List.map ( fun (t,v) -> let k = tokenFoldedKey t in (k,v)) tvs
        kvs
    go empty

  // Legacy unbounded variant kept for callers (including the in-tree test
  // suite) that don't want a size cap.
  let decodeSimple (dyntbl : DynamicTable) (rbuf : MemoryStream) : HeaderList =
    decodeSimpleBounded dyntbl None rbuf

  let decodeHeader (dyntbl : DynamicTable) (inp: byte array) : HeaderList =
    decodeHPACK dyntbl inp decodeSimple

  /// Like `decodeHeader` but caps the cumulative decoded header-list size at
  /// `maxListSize` bytes (RFC 7541 §4.1 accounting). Passing `None` is
  /// equivalent to `decodeHeader`. Used by the HTTP/2 layer to enforce
  /// SETTINGS_MAX_HEADER_LIST_SIZE and defend against HPACK amplification
  /// ("HTTP/2 bomb") attacks.
  let decodeHeaderBounded (dyntbl : DynamicTable) (maxListSize : int option)
                          (inp: byte array) : HeaderList =
    decodeHPACK dyntbl inp (fun dt rb -> decodeSimpleBounded dt maxListSize rb)
