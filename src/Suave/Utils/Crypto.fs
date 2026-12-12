/// Small crypto module that can do HMACs and generate random strings to use
/// as keys, as well as create a 'cryptobox'; i.e. a AES256+HMACSHA256 box with
/// compressed plaintext contents so that they can be easily stored in cookies.
module Suave.Utils.Crypto

open System
open System.IO
open System.IO.Compression
open System.Text
open System.Security.Cryptography

/// The default hmac algorithm
[<Literal>]
let HMACAlgorithm = "HMACSHA256"

/// The length of the HMAC value in number of bytes
[<Literal>]
let HMACLength = 32us // = 256 / 8

/// Calculate the HMAC of the passed data given a private key
let hmacAtOffset (key : byte []) offset count (data : byte[]) =
  use hmac = HMAC.Create(HMACAlgorithm)
  hmac.Key <- key
  hmac.ComputeHash (data, offset, count)

let hmacOfBytes key (data : byte []) =
  hmacAtOffset key 0 (data.Length) data

/// Calculate the HMAC value given the key
/// and a seq of string-data which will be concatenated in its order and hmac-ed.
let hmacOfText (key : byte []) (data : seq<string>) =
  hmacOfBytes key (String.Concat data |> Encoding.UTF8.GetBytes)

/// # bits in key
let KeySize   = 256us

/// # bytes in key
let KeyLength = KeySize / 8us

/// # bits in block
let BlockSize = 128us

/// # bytes in IV
/// 16 bytes for 128 bit blocks
let IVLength = BlockSize / 8us

/// the global crypto-random pool for uniform and therefore cryptographically
/// secure random values
let cryptRandom = RandomNumberGenerator.Create()

/// Fills the passed array with random bytes
let randomize (bytes : byte []) =
  cryptRandom.GetBytes bytes
  bytes

/// Generates a string key from the available characters with the given key size.
let generateKey (keyLength : uint16) =
  Array.zeroCreate<byte> (int keyLength) |> randomize

let generateStdKey () =
  generateKey KeyLength

let generateIV (ivLength : uint16) =
  Array.zeroCreate<byte> (int ivLength) |> randomize

let generateStdIV () =
  generateIV IVLength

/// key: 32 bytes for 256 bit key
/// Returns a new key and a new iv as two byte arrays as a tuple.
let generateKeys () =
  generateStdKey (), generateStdIV ()

type SecretboxEncryptionError =
  | InvalidKeyLength of string
  | EmptyMessageGiven

type SecretboxDecryptionError =
  | TruncatedMessage of string
  | AlteredOrCorruptMessage of string
  /// Sealed data (see `seal`) whose expiry has passed.
  | ExpiredMessage of string

let private secretboxInit key iv =
  let aes = Aes.Create()

  aes.KeySize   <- int KeySize
  aes.BlockSize <- int BlockSize
  aes.Mode      <- CipherMode.CBC
  aes.Padding   <- PaddingMode.PKCS7
  aes.IV        <- iv
  aes.Key       <- key
  aes

let secretbox (key : byte []) (msg : byte []) =
  if key.Length <> int KeyLength then
    Choice2Of2 (InvalidKeyLength ("key should be " + (KeyLength.ToString()) + " bytes but was " + (key.Length.ToString()) + " bytes"  ))
  elif msg.Length = 0 then
    Choice2Of2 EmptyMessageGiven
  else
    let iv  = generateStdIV ()
    use aes = secretboxInit key iv

    let createCipherText (msg : byte []) (key : byte []) (iv : byte []) =
      use enc      = aes.CreateEncryptor(key, iv)
      use cipher   = new MemoryStream()
      use crypto   = new CryptoStream(cipher, enc, CryptoStreamMode.Write)
      let bytes = msg |> Compression.gzipEncode
      crypto.Write (bytes, 0, bytes.Length)
      crypto.FlushFinalBlock()
      cipher.ToArray()

    use cipherText = new MemoryStream()

    let bw  = new BinaryWriter(cipherText)
    bw.Write iv
    bw.Write (createCipherText msg key iv)
    bw.Flush ()

    let hmac = hmacOfBytes key (cipherText.ToArray())
    bw.Write hmac
    bw.Dispose()

    Choice1Of2 (cipherText.ToArray())

let secretboxOfText (key : byte []) (msg : string) =
  secretbox key (Encoding.UTF8.GetBytes msg)

/// Compare two byte arrays in constant time, bounded by the length of the
/// longest byte array.
let equalsConstantTime (bits: byte []) (bobs: byte []) =
  let mutable xx = uint32 bits.Length ^^^ uint32 bobs.Length
  let mutable i = 0
  while i < bits.Length && i < bobs.Length do
    xx <- xx ||| uint32 (bits.[i] ^^^ bobs.[i])
    i <- i + 1
  xx = 0u

let secretboxOpen (key : byte []) (cipherText : byte []) =
  // The length is checked before the HMAC is located: a message shorter than
  // the HMAC used to throw (a negative offset) instead of being reported.
  if cipherText.Length < int (HMACLength + IVLength) then
    Choice2Of2 (
      TruncatedMessage ("cipher text length was " + (cipherText.Length.ToString()) + " but expected >= " + (HMACLength + IVLength).ToString()))
  else
  let hmacCalc = hmacAtOffset key 0 (cipherText.Length - int HMACLength) cipherText
  let hmacGiven = Array.zeroCreate<byte> (int HMACLength)
  Array.blit cipherText (cipherText.Length - int HMACLength) // from
             hmacGiven  0                                    // to
             (int HMACLength)                                // # bytes for hmac

  if not (equalsConstantTime hmacCalc hmacGiven) then
    Choice2Of2 (AlteredOrCorruptMessage "calculated HMAC does not match expected/given")
  else
    let iv = Array.zeroCreate<byte> (int IVLength)
    Array.blit cipherText 0
               iv 0
               (int IVLength)
    use aes     = secretboxInit key iv
    use denc    = aes.CreateDecryptor(key, iv)
    use plain   = new MemoryStream()
    use crypto  = new CryptoStream(plain, denc, CryptoStreamMode.Write)
    crypto.Write(cipherText, int IVLength, cipherText.Length - int IVLength - int HMACLength)
    crypto.FlushFinalBlock()
    Choice1Of2 (plain.ToArray() |> Compression.gzipDecode)

let secretboxOpenAsString keyText cipherText =
  secretboxOpen keyText cipherText |> Choice.map Encoding.UTF8.GetString

// ---------------------------------------------------------------------------
// Sealing: the format Suave's cookies use.
//
// Unlike `secretbox`, which uses the one key for AES and the HMAC, compresses
// the plaintext and carries no expiry, `seal`:
//   * derives an encryption key and a MAC key from the key with HKDF-SHA256,
//     both bound to a purpose (Suave uses the cookie's name), so data sealed
//     for one purpose does not open for another;
//   * puts an expiry inside the authenticated data, checked by `unseal`, so a
//     copied value stops working once it passes;
//   * does not compress (compressing data an attacker partly controls before
//     encrypting it leaks it through the length).
//
// Layout: version (1) | IV (16) | AES-256-CBC(fields | message) | HMAC-SHA256
// over everything before it (32). The fields are 8-byte big-endian Unix
// times in milliseconds: version 2 has the expiry (0 for none); version 3,
// written by `sealIssued`, has the expiry and when the data was first issued.
// ---------------------------------------------------------------------------

/// The format version `seal` writes.
[<Literal>]
let private SealVersion = 2uy

/// The format version `sealIssued` writes.
[<Literal>]
let private SealVersionIssued = 3uy

/// The encryption and MAC keys for `purpose`, derived from `key`.
let private sealKeys (key : byte []) (purpose : string) =
  let derive (label : string) =
    HKDF.DeriveKey(HashAlgorithmName.SHA256, key, int KeyLength, null,
                   Encoding.UTF8.GetBytes("Suave.Crypto.seal/" + label + "/" + purpose))
  derive "enc", derive "mac"

let private sealFields (key : byte []) (purpose : string) (version : byte) (fields : int64 []) (msg : byte []) =
  if key.Length <> int KeyLength then
    Choice2Of2 (InvalidKeyLength ("key should be " + (KeyLength.ToString()) + " bytes but was " + (key.Length.ToString()) + " bytes"))
  else
    let encKey, macKey = sealKeys key purpose
    let header = 8 * fields.Length
    let plain = Array.zeroCreate<byte> (header + msg.Length)
    fields |> Array.iteri (fun i field -> Buffers.Binary.BinaryPrimitives.WriteInt64BigEndian(Span<byte>(plain, 8 * i, 8), field))
    Array.blit msg 0 plain header msg.Length
    let iv = generateStdIV ()
    use aes = Aes.Create()
    aes.Key <- encKey
    let cipher = aes.EncryptCbc(plain, iv, PaddingMode.PKCS7)
    let macStart = 1 + iv.Length + cipher.Length
    let out = Array.zeroCreate<byte> (macStart + int HMACLength)
    out.[0] <- version
    Array.blit iv 0 out 1 iv.Length
    Array.blit cipher 0 out (1 + iv.Length) cipher.Length
    let mac = HMACSHA256.HashData(macKey, ReadOnlySpan<byte>(out, 0, macStart))
    Array.blit mac 0 out macStart mac.Length
    Choice1Of2 out

let private expiryField (expires : DateTimeOffset option) =
  match expires with Some e -> e.ToUnixTimeMilliseconds() | None -> 0L

/// Encrypt and authenticate `msg` for `purpose` with `key` (KeyLength bytes),
/// valid until `expires` (for ever with None). Open it with `unseal` and the
/// same key and purpose.
let seal (key : byte []) (purpose : string) (expires : DateTimeOffset option) (msg : byte []) =
  sealFields key purpose SealVersion [| expiryField expires |] msg

/// Like `seal`, and also seals `issued`, when the data was first issued,
/// which `unsealIssued` returns: what `Cookie.absoluteLifetime` counts from.
let internal sealIssued (key : byte []) (purpose : string) (expires : DateTimeOffset option) (issued : DateTimeOffset) (msg : byte []) =
  sealFields key purpose SealVersionIssued [| expiryField expires; issued.ToUnixTimeMilliseconds() |] msg

/// Like `unseal`, and also returns when the data was first issued, for data
/// `sealIssued` sealed (None for data `seal` sealed).
let internal unsealIssued (key : byte []) (purpose : string) (now : DateTimeOffset) (sealed : byte []) =
  let ivLength = int IVLength
  let minLength = 1 + ivLength + 16 + int HMACLength // one cipher block at least
  if sealed.Length < minLength then
    Choice2Of2 (TruncatedMessage ("sealed data length was " + sealed.Length.ToString() + " but expected >= " + minLength.ToString()))
  elif sealed.[0] <> SealVersion && sealed.[0] <> SealVersionIssued then
    Choice2Of2 (AlteredOrCorruptMessage "unknown sealed data format")
  else
    let header = if sealed.[0] = SealVersionIssued then 16 else 8
    let encKey, macKey = sealKeys key purpose
    let macStart = sealed.Length - int HMACLength
    let expected = HMACSHA256.HashData(macKey, ReadOnlySpan<byte>(sealed, 0, macStart))
    if not (CryptographicOperations.FixedTimeEquals(ReadOnlySpan<byte>(expected), ReadOnlySpan<byte>(sealed, macStart, int HMACLength))) then
      Choice2Of2 (AlteredOrCorruptMessage "calculated HMAC does not match expected/given")
    else
      let iv = Array.sub sealed 1 ivLength
      use aes = Aes.Create()
      aes.Key <- encKey
      let plain =
        try aes.DecryptCbc(ReadOnlySpan<byte>(sealed, 1 + ivLength, macStart - 1 - ivLength), ReadOnlySpan<byte>(iv), PaddingMode.PKCS7)
        with :? CryptographicException -> null
      if isNull plain || plain.Length < header then
        Choice2Of2 (AlteredOrCorruptMessage "sealed data does not decrypt")
      else
        let expiry = Buffers.Binary.BinaryPrimitives.ReadInt64BigEndian(ReadOnlySpan<byte>(plain, 0, 8))
        if expiry <> 0L && now.ToUnixTimeMilliseconds() >= expiry then
          Choice2Of2 (ExpiredMessage ("sealed data expired at " + DateTimeOffset.FromUnixTimeMilliseconds(expiry).ToString("R")))
        else
          let issued =
            if header = 16 then Some (DateTimeOffset.FromUnixTimeMilliseconds(Buffers.Binary.BinaryPrimitives.ReadInt64BigEndian(ReadOnlySpan<byte>(plain, 8, 8))))
            else None
          Choice1Of2 (Array.sub plain header (plain.Length - header), issued)

/// Open data sealed by `seal` with the same key and purpose: the message, or
/// an error when the data is truncated, altered, sealed with another key or
/// for another purpose, in another format (including `secretbox`'s), or
/// expired at `now`.
let unseal (key : byte []) (purpose : string) (now : DateTimeOffset) (sealed : byte []) =
  match unsealIssued key purpose now sealed with
  | Choice1Of2 (msg, _) -> Choice1Of2 msg
  | Choice2Of2 err -> Choice2Of2 err