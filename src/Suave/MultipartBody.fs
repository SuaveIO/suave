namespace Suave

open System
open System.Collections.Generic
open System.IO
open System.Text
open Suave.Utils.Parsing
open Suave.Runtime

/// Parses a `multipart/form-data` body that is already in memory, as an
/// HTTP/2 request body is, into the same fields and uploads that the HTTP/1.1
/// parser in `ConnectionFacade` reads from the connection: a part with a file
/// name becomes an `HttpUpload` (written to a temp file, or to
/// `filePartSink`), any other part a field, and a `multipart/mixed` part is
/// read as several values of its field.
module internal MultipartBody =

  let private indexOf (haystack : byte[]) (needle : byte[]) (from : int) =
    if from > haystack.Length then -1
    else
      match ReadOnlySpan<byte>(haystack, from, haystack.Length - from).IndexOf(ReadOnlySpan<byte>(needle)) with
      | -1 -> -1
      | i -> from + i

  /// The header lines of a part, with lowercase names.
  let private parseHeaders (text : string) =
    text.Split([| "\r\n" |], StringSplitOptions.RemoveEmptyEntries)
    |> Array.choose (fun line ->
        match line.IndexOf ':' with
        | -1 -> None
        | i -> Some (line.Substring(0, i).Trim().ToLowerInvariant(), line.Substring(i + 1).Trim()))
    |> List.ofArray

  let private header name (headers : (string * string) list) =
    headers |> List.tryPick (fun (n, v) -> if n = name then Some v else None)

  /// The parts of `body` between delimiters `--boundary`, as (headers, data).
  /// Anything before the first delimiter (a preamble) and after the closing
  /// one (an epilogue) is ignored, as RFC 2046 §5.1.1 requires.
  let private parts (body : byte[]) (boundary : string) : Result<((string * string) list * ArraySegment<byte>) list, string> =
    let delimiter = Encoding.ASCII.GetBytes("--" + boundary)
    let nextDelimiter = Encoding.ASCII.GetBytes("\r\n--" + boundary)
    let headEnd = "\r\n\r\n"B
    match indexOf body delimiter 0 with
    | -1 -> Result.Error "No multipart boundary found"
    | first ->
      let found = ResizeArray()
      let mutable pos = first + delimiter.Length
      let mutable error = None
      let mutable closed = false
      while not closed && error.IsNone do
        if pos + 2 <= body.Length && body.[pos] = byte '-' && body.[pos + 1] = byte '-' then
          closed <- true
        elif pos + 2 <= body.Length && body.[pos] = 13uy && body.[pos + 1] = 10uy then
          // The CRLF after the delimiter starts the header block, so a part
          // with no headers is CRLF CRLF straight after the delimiter.
          match indexOf body headEnd pos with
          | -1 -> error <- Some "Invalid multipart part"
          | endOfHead ->
            let headStart = pos + 2
            let headers =
              if endOfHead <= headStart then []
              else parseHeaders (Encoding.UTF8.GetString(body, headStart, endOfHead - headStart))
            let dataStart = endOfHead + 4
            match indexOf body nextDelimiter dataStart with
            | -1 -> error <- Some "Unterminated multipart part"
            | dataEnd ->
              found.Add((headers, ArraySegment<byte>(body, dataStart, dataEnd - dataStart)))
              pos <- dataEnd + nextDelimiter.Length
        else
          error <- Some "Invalid multipart format"
      match error with
      | Some e -> Result.Error e
      | None -> Ok (List.ofSeq found)

  /// The file name in a part's Content-Disposition parameters: `filename*`
  /// (RFC 5987, UTF-8 only) or `filename`, as the HTTP/1.1 parser reads it.
  let private fileName (ps : Dictionary<string, string>) =
    match ps.TryGetValue "filename*" with
    | true, value ->
      let ix = value.IndexOf "''"
      if ix > 0 && value.Substring(0, ix).ToLowerInvariant() = "utf-8" then
        Ok (Net.WebUtility.UrlDecode(value.Substring(ix + 2)))
      else
        Result.Error "Unsupported or invalid filename encoding"
    | _ ->
      match ps.TryGetValue "filename" with
      | true, value -> Ok (value.Trim('"'))
      | _ -> Result.Error "Key 'filename' was not present in 'content-disposition'"

  /// True when a part's Content-Disposition parameters name a file, which
  /// makes the part an upload whether or not it has a Content-Type.
  let hasFileName (ps : Dictionary<string, string>) =
    ps.ContainsKey "filename" || ps.ContainsKey "filename*"

  /// The type of a file part without a Content-Type (RFC 7578 §4.4).
  let defaultContentType = "text/plain"

  /// True for the part a browser sends for a file input left empty: no name and
  /// no content. It gives no upload; an empty file that has a name does.
  let isUnselectedFile (name : string) (length : int64) = length = 0L && name = ""

  /// Writes a file part to a new temp file, recorded in `tempFiles`.
  let tempFileWriter (tempFiles : List<string>) fieldName name contentType : FilePartWriter =
    let path = Path.GetTempFileName()
    tempFiles.Add path
    // Not `FileMode.Truncate`, although the file is empty: ext4 starts writing a
    // truncated file to disk as soon as it is closed, and deleting it after the
    // response then waits for the disk, blocking a thread pool thread.
    { stream    = new FileStream(path, FileMode.Open) :> Stream
      onSuccess = fun () ->
        { fieldName = fieldName; fileName = name; mimeType = contentType; tempFilePath = path }
      onError   = fun () -> try File.Delete path with _ -> () }

  /// Write a file part to `filePartSink`, or to a temp file recorded in
  /// `tempFiles`. An unselected file input gives no upload, as over HTTP/1.1.
  let private writeFile (runtime : HttpRuntime) (tempFiles : List<string>) fieldName name contentType (data : ArraySegment<byte>) =
    if isUnselectedFile name (int64 data.Count) then None
    else
      let writer =
        match runtime.filePartSink with
        | Some sink -> sink fieldName name contentType
        | None -> tempFileWriter tempFiles fieldName name contentType
      try
        writer.stream.Write(data.Array, data.Offset, data.Count)
        writer.stream.Dispose()
        Some (writer.onSuccess ())
      with _ ->
        (try writer.stream.Dispose() with _ -> ())
        writer.onError ()
        reraise ()

  let private text (data : ArraySegment<byte>) = Globals.UTF8.GetString(data.Array, data.Offset, data.Count)

  /// The values of a `multipart/mixed` part of field `fieldName`: parts with
  /// a file name or a Content-Type are files, others fields.
  let private addMixed runtime tempFiles (files : List<HttpUpload>) (fields : List<string * string>) fieldName body boundary =
    match parts body boundary with
    | Result.Error e -> Result.Error e
    | Ok found ->
      let mutable error = None
      for (headers, data) in found do
        if error.IsNone then
          let ps = headerParams (defaultArg (header "content-disposition" headers) "")
          match header "content-type" headers with
          | None when not (hasFileName ps) -> fields.Add((fieldName, text data))
          | contentType ->
            match fileName ps with
            | Ok name ->
              writeFile runtime tempFiles fieldName name (defaultArg contentType defaultContentType) data
              |> Option.iter files.Add
            | Result.Error e -> error <- Some e
      match error with
      | Some e -> Result.Error e
      | None -> Ok ()

  /// Parse `body`, a `multipart/form-data` body with Content-Type
  /// `contentType`, adding its fields and uploads to `fields` and `files`.
  /// Temp files are recorded in `tempFiles` for the caller to delete once the
  /// response is written. Error when the body is malformed.
  let parse (runtime : HttpRuntime) (contentType : string) (body : byte[])
            (files : List<HttpUpload>) (fields : List<string * string>) (tempFiles : List<string>) : Result<unit, string> =
    match parseBoundary contentType with
    | "" -> Result.Error "Missing multipart boundary"
    | boundary ->
      match parts body boundary with
      | Result.Error e -> Result.Error e
      | Ok found ->
        let mutable error = None
        for (headers, data) in found do
          if error.IsNone then
            match header "content-disposition" headers with
            | None -> error <- Some "Missing 'content-disposition'"
            | Some disposition ->
              let ps = headerParams disposition
              match ps.TryGetValue "name" with
              | false, _ -> error <- Some "Key 'name' was not present in 'content-disposition'"
              | true, rawName ->
                let fieldName = rawName.Trim('"')
                match header "content-type" headers with
                | Some ct when ct.StartsWith("multipart/mixed", StringComparison.OrdinalIgnoreCase) ->
                  let nested = Array.sub data.Array data.Offset data.Count
                  match addMixed runtime tempFiles files fields fieldName nested (parseBoundary ct) with
                  | Result.Error e -> error <- Some e
                  | Ok () -> ()
                | ct when hasFileName ps ->
                  match fileName ps with
                  | Ok name ->
                    writeFile runtime tempFiles fieldName name (defaultArg ct defaultContentType) data
                    |> Option.iter files.Add
                  | Result.Error e -> error <- Some e
                | _ -> fields.Add((fieldName, text data))
        match error with
        | Some e -> Result.Error e
        | None -> Ok ()