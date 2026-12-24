module Suave.Tests.Parsing

open Expecto
open System
open System.IO
open System.Net.Http
open System.Net.Http.Headers
open System.Text
open Suave
open Suave.Operators
open Suave.Filters
open Suave.RequestErrors
open Suave.Successful
open Suave.Utils
open Suave.Tests.TestUtilities
open Suave.Testing
open Suave.Utils.Parsing

[<Tests>]
let parseQuery =
  testList "http parser tests" [
    testCase "can parse query with =" <| fun _ ->
      let subject =
        Parsing.parseData "bewit=c&d=Q%3D%3D&r=https%3A%2F%2Fqvitoo.dev%3A8080%2F"
      Expect.equal subject.Length 3 "Should have three values"

      let actual = subject.[1] |> snd |> Option.get
      Expect.equal actual "Q==" "Should contain Q=="

    testCase "can parse empty query" <| fun _ ->
      let subject =
        Parsing.parseData ""
      Expect.equal subject.Length 0 "Should be empty list"

    testCase "can parse equal signs in query" <| fun _ ->

      let subject =
        Parsing.parseData "q=a=b"
      Expect.equal subject.Length 1 "Should have one value"
      let actual = subject.[0] |> snd |> Option.get
      Expect.equal actual "a=b" "Should contain a=b"

    testCase "can parse query with missing values" <| fun _ ->
      let subject =
        Parsing.parseData "a=1&b=&c=3&d"
      Expect.equal subject.Length 4 "Should have four values"

      let actualB = subject.[1] |> snd |> Option.get
      Expect.equal actualB "" "b should be empty string"

      let actualD = subject.[3] |> snd
      Expect.equal actualD (Some("")) "d should be Some(\"\")"

    testCase "can parse query with multiple =" <| fun _ ->
      let subject =
        Parsing.parseData "a==1==&b===2==="
      Expect.equal subject.Length 2 "Should have two values"
      let actualA = subject.[0] |> snd |> Option.get
      Expect.equal actualA "=1==" "a should be '=1=='"
      let actualB = subject.[1] |> snd |> Option.get
      Expect.equal actualB "==2===" "b should be '==2==='"

    testCase "can parse query with empty values only" <| fun _ ->
      let subject =
        Parsing.parseData "a=&b=&c="
      Expect.equal subject.Length 3 "Should have three values"
      let actualA = subject.[0] |> snd |> Option.get
      Expect.equal actualA "" "a should be empty string"
      let actualB = subject.[1] |> snd |> Option.get
      Expect.equal actualB "" "b should be empty string"
      let actualC = subject.[2] |> snd |> Option.get
      Expect.equal actualC "" "c should be empty string"

    testCase "can parse query with no keys only values" <| fun _ ->
      let subject =
        Parsing.parseData "=1&=2&=3"
      Expect.equal subject.Length 3 "Should have three values"
      let actual1 = subject.[0] |> snd |> Option.get
      Expect.equal actual1 "1" "first value should be '1'"
      let actual2 = subject.[1] |> snd |> Option.get
      Expect.equal actual2 "2" "second value should be '2'"
      let actual3 = subject.[2] |> snd |> Option.get
      Expect.equal actual3 "3" "third value should be '3'"

    testCase "can parse query with only keys no values" <| fun _ ->
      let subject =
        Parsing.parseData "a&b&c"
      Expect.equal subject.Length 3 "Should have three values"
      let actualA = subject.[0] |> snd |> Option.get
      Expect.equal actualA "" "a should be empty string"
      let actualB = subject.[1] |> snd |> Option.get
      Expect.equal actualB "" "b should be empty string"
      let actualC = subject.[2] |> snd |> Option.get
      Expect.equal actualC "" "c should be empty string"  

    testCase "can parse query with mixed cases" <| fun _ ->
      let subject =
        Parsing.parseData "a=1&b&c=&=4&=&&d==5=="
      Expect.equal subject.Length 6 "Should have six values"
      let actualA = subject.[0] |> snd |> Option.get
      Expect.equal actualA "1" "a should be '1'"
      let actualB = subject.[1] |> snd |> Option.get
      Expect.equal actualB "" "b should be empty string"
      let actualC = subject.[2] |> snd |> Option.get
      Expect.equal actualC "" "c should be empty string"
      let actualFirstEmptyKey = subject.[3] |> snd |> Option.get
      Expect.equal actualFirstEmptyKey "4" "first empty key should be '4'"
      let actualSecondEmptyKey = subject.[4] |> snd |> Option.get
      Expect.equal actualSecondEmptyKey "" "second empty key should be empty string"
      let actualD = subject.[5] |> snd |> Option.get
      Expect.equal actualD "=5==" "d should be '=5=='"

    testCase "decodes encoded brackets in names" <| fun _ ->
      let subject =
        Parsing.parseData "line_items%5B0%5D%5Bquantity%5D=1&line_items%5B0%5D%5Bprice%5D=price_123"
      Expect.equal subject
        [ "line_items[0][quantity]", Some "1"; "line_items[0][price]", Some "price_123" ] "names decoded"

    testCase "decodes + in names as spaces" <| fun _ ->
      Expect.equal (Parsing.parseData "first+name=Jane+Doe") [ "first name", Some "Jane Doe" ] "name and value decoded"

    testCase "decodes %3D in names and keeps = in values" <| fun _ ->
      Expect.equal (Parsing.parseData "a%3Db=c=d") [ "a=b", Some "c=d" ] "name with encoded ="

    testCase "decodes a bare encoded key in a query string" <| fun _ ->
      Expect.equal (Parsing.parseQuery "filter%5Bactive%5D&x=1") [ "filter[active]", None; "x", Some "1" ] "bare key decoded"

    ]

[<Tests>]
let queryString cfg =
  let runWithConfig = runWith cfg
  let withQuery q = { HttpRequest.empty with rawQuery = q }

  let dump =
    request (fun r ->
      r.query
      |> List.map (fun (k, v) -> k + ":" + (match v with Some v -> "Some " + v | None -> "None"))
      |> String.concat ","
      |> fun s -> OK (s + "|" + string (r.queryFlag "flag")))

  testList "query string" [
    testCase "a key without value is (key, None)" <| fun _ ->
      Expect.equal (withQuery "flag").query [ "flag", None ] "bare key"

    testCase "a key with empty value is (key, Some \"\")" <| fun _ ->
      Expect.equal (withQuery "empty=").query [ "empty", Some "" ] "key="
      Expect.equal ((withQuery "empty=").queryParamOpt "empty") (Some ("empty", Some "")) "queryParamOpt"

    testCase "repeated and mixed keys" <| fun _ ->
      Expect.equal (withQuery "tag=a&tag=b&flag&empty=").query
        [ "tag", Some "a"; "tag", Some "b"; "flag", None; "empty", Some "" ] "query"
      Expect.equal ((withQuery "tag=a&flag").queryParamOpt "flag") (Some ("flag", None)) "queryParamOpt"

    testCase "queryFlag ?flag => true" <| fun _ ->
      Expect.isTrue ((withQuery "flag").queryFlag "flag") "?flag"

    testCase "queryFlag ?flag=true => true" <| fun _ ->
      Expect.isTrue ((withQuery "flag=true").queryFlag "flag") "?flag=true"

    testCase "queryFlag ?flag=false => false" <| fun _ ->
      Expect.isFalse ((withQuery "flag=false").queryFlag "flag") "?flag=false"

    testCase "queryFlag ?flag=apa => false" <| fun _ ->
      Expect.isFalse ((withQuery "flag=apa").queryFlag "flag") "?flag=apa"

    testCase "queryFlag ? => false" <| fun _ ->
      Expect.isFalse ((withQuery "").queryFlag "flag") "?"
      Expect.equal (withQuery "").query [] "empty query"

    testCase "queryFlag ?flag= => false" <| fun _ ->
      Expect.isFalse ((withQuery "flag=").queryFlag "flag") "?flag="

    testCase "over the wire" <| fun _ ->
      let actual = runWithConfig dump |> reqQuery HttpMethod.GET "/" "tag=a&tag=b&flag&empty="
      Expect.equal actual "tag:Some a,tag:Some b,flag:None,empty:Some |True" "parsed by a live server"

    testCase "over the wire, ? only" <| fun _ ->
      let actual = runWithConfig dump |> reqQuery HttpMethod.GET "/" ""
      Expect.equal actual "|False" "no query"

    testCase "form keys without value are still (key, Some \"\")" <| fun _ ->
      let r = { HttpRequest.empty with rawForm = Encoding.ASCII.GetBytes "a=1&b&c=" }
      Expect.equal r.form [ "a", Some "1"; "b", Some ""; "c", Some "" ] "form"

    testCase "formData finds a field by its decoded name" <| fun _ ->
      let r = { HttpRequest.empty with rawForm = Encoding.ASCII.GetBytes "line_items%5B0%5D%5Bquantity%5D=2" }
      Expect.equal (r.formData "line_items[0][quantity]") (Choice1Of2 "2") "formData"

    testCase "formData over the wire, FormUrlEncodedContent names" <| fun _ ->
      let app =
        request (fun r ->
          match r.formData "line_items[0][quantity]" with
          | Choice1Of2 v -> OK v
          | Choice2Of2 _ -> OK "missing")
      let content =
        new FormUrlEncodedContent([ Collections.Generic.KeyValuePair("line_items[0][quantity]", "3") ])
      let actual = runWithConfig app |> req HttpMethod.POST "/" (Some (content :> System.Net.Http.HttpContent))
      Expect.equal actual "3" "parsed by a live server"
    ]

[<Tests>]
let parsingMultipart cfg =
  let runWithConfig = runWith cfg

  let postData1 = readBytes "request.txt"
  let postData2 = readText "request-1.txt"
  let postData3 = readText "request-2.txt"

  let testUrlEncodedForm fieldName =
    request (fun r ->
      match r.formData fieldName  with
      | Choice1Of2 str -> OK str
      | Choice2Of2 _ -> OK "field-does-not-exists")

  let testMultipartForm =
    request (fun r ->
      match getFirst r.multiPartFields "From" with
      | Choice1Of2 str -> OK str
      | Choice2Of2 _ -> OK "field-does-not-exists")

  let byteArrayContent = new ByteArrayContent(postData1)
  byteArrayContent.Headers.TryAddWithoutValidation("Content-Type","multipart/form-data; boundary=99233d57-854a-4b17-905b-ae37970e8a39") |> ignore

  testList "http parser tests" [
    testCase "parsing a large multipart form" <| fun _ ->
      let actual = runWithConfig testMultipartForm |> req HttpMethod.POST "/" (Some byteArrayContent)
      Expect.equal actual "Bob <bob@wishfulcoding.mailgun.org>" "Should return correct value"

    testCase "parsing a large urlencoded form data - stripped-text" <| fun _ ->
      Assert.Equal("", "hallo wereld",
        runWithConfig (testUrlEncodedForm "stripped-text") |> reqGZip HttpMethod.POST "/" (Some <| new StringContent(postData2, Encoding.UTF8, "application/x-www-form-urlencoded")))

    testCase "parsing a large urlencoded form data - from" <| fun _ ->
      Assert.Equal("", "Pepijn de Vos <pepijndevos@gmail.com>",
        runWithConfig (testUrlEncodedForm "from") |> reqGZip HttpMethod.POST "/" (Some <| new StringContent(postData3, Encoding.UTF8, "application/x-www-form-urlencoded")))

    testCase "parsing a large urlencoded form data - subject" <| fun _ ->
      Assert.Equal("", "no attachment 2",
        runWithConfig (testUrlEncodedForm "subject") |> reqGZip HttpMethod.POST "/" (Some <| new StringContent(postData3, Encoding.UTF8, "application/x-www-form-urlencoded")))

    testCase "parsing a large urlencoded form data - body-plain" <| fun _ ->
      Assert.Equal("", "identifier 123abc",
        runWithConfig (testUrlEncodedForm "body-plain") |> reqGZip HttpMethod.POST "/" (Some <| new StringContent(postData3, Encoding.UTF8, "application/x-www-form-urlencoded")))

    testCase "parsing a large urlencoded form data - body-html" <| fun _ ->
      Assert.Equal("", "field-does-not-exists",
        runWithConfig (testUrlEncodedForm "body-html") |> reqGZip HttpMethod.POST "/" (Some <| new StringContent(postData3, Encoding.UTF8, "application/x-www-form-urlencoded")))
  ]

open System.Net
open System.Net.Sockets

[<Tests>]
let parsingMultipart2 cfg =
  let ip, port =
    let binding = SuaveConfig.firstBinding cfg
    binding.socketBinding.ip,
    int binding.socketBinding.port

  let app =
    choose
      [ POST
        >=> choose [
            path "/filecount" >=> warbler (fun ctx ->
              OK (string ctx.request.files.Count))

            path "/filenames"
              >=> Writers.setMimeType "application/json"
              >=> warbler (fun ctx ->
                  //printfn "inside suave"
                  ctx.request.files
                  |> Seq.map (fun f ->
                    "\"" + f.fileName + "\"")
                  |> String.concat ","
                  |> fun files -> "[" + files + "]"
                  |> OK)

            path "/parts"
              >=> request (fun r ->
                let fields = r.multiPartFields |> Seq.map (fun (k, v) -> k + "=" + v)
                let files = r.files |> Seq.map (fun f -> f.fileName)
                OK (String.concat ";" (Seq.append fields files)))

            path "/msgid"
              >=> request (fun r ->
                match r.multiPartFields |> Seq.tryFind (fst >> (=) "messageId") with
                | Some (_, yep) -> OK yep
                | None -> NOT_FOUND "Nope... Not found"
              )

            NOT_FOUND "Nope."
        ]
      ]

  let runWithConfig = runWith cfg //{ cfg with logger = Loggers.ConsoleWindowLogger(LogLevel.Verbose) }

  let sendRecvRaw (data : byte []) =
    use sender = new Socket(AddressFamily.InterNetwork, SocketType.Stream, ProtocolType.Tcp)
    sender.Connect (new IPEndPoint(ip, port))
    let written = sender.Send data
    Expect.equal written data.Length "same written as given"

    let respBuf = Array.zeroCreate<byte> 0x100
    let resp = sender.Receive respBuf
    ASCII.toStringAtOffset respBuf 0 resp

  let sendRecv (data : byte []) =
    let client = new TcpClient(string ip, port)
    use stream = client.GetStream()
    stream.Write(data, 0, data.Length)

    use streamReader = new StreamReader(stream)
    streamReader.ReadToEnd()

  // A multipart/mixed part that is followed by another form-data part. After
  // the nested parts, the parser skips the rest of the outer boundary line.
  let mixedThenField =
    let body =
      String.concat "\r\n"
        [ "--outer"
          "Content-Type: multipart/mixed; boundary=inner"
          "Content-Disposition: form-data; name=\"files\""
          ""
          "--inner"
          "Content-Disposition: file; filename=\"file1.txt\""
          "Content-Type: text/plain"
          ""
          "Hello World"
          "--inner--"
          "--outer"
          "Content-Disposition: form-data; name=\"after\""
          ""
          "tail"
          "--outer--"
          "" ]
    let head =
      String.concat "\r\n"
        [ "POST /parts HTTP/1.1"
          "Content-Type: multipart/form-data; boundary=outer"
          sprintf "Content-Length: %d" (Encoding.ASCII.GetByteCount body)
          "Connection: close"
          "Host: localhost"
          ""
          "" ]
    head + body

  let sendChunksRecv (chunks : string list) =
    use client = new TcpClient(string ip, port)
    use stream = client.GetStream()
    for chunk in chunks do
      let bytes = Encoding.ASCII.GetBytes chunk
      stream.Write(bytes, 0, bytes.Length)
      stream.Flush()
      Threading.Thread.Sleep 200
    use streamReader = new StreamReader(stream)
    streamReader.ReadToEnd()

  testList "sending funky multiparts" [
    testCase "multipart/mixed part followed by another field" <| fun _ ->
      let ctx = runWithConfig app
      try
        let subject = sendChunksRecv [ mixedThenField ]
        Expect.stringContains subject "HTTP/1.1 200 OK" "Expecting 200 OK"
        Expect.stringContains subject "after=tail;file1.txt" "Expecting the field after the mixed part"
      finally
        disposeContext ctx

    testCase "multipart/mixed part followed by another field, outer boundary arriving later" <| fun _ ->
      let ctx = runWithConfig app
      try
        // Split right after the nested closing boundary, so skipping the rest
        // of the outer boundary has to wait for the second chunk.
        let splitAt = mixedThenField.IndexOf "--inner--\r\n" + "--inner--\r\n".Length
        let subject =
          sendChunksRecv [ mixedThenField.Substring(0, splitAt); mixedThenField.Substring splitAt ]
        Expect.stringContains subject "HTTP/1.1 200 OK" "Expecting 200 OK"
        Expect.stringContains subject "after=tail;file1.txt" "Expecting the field after the mixed part"
      finally
        disposeContext ctx

    testCase "sending two files under same form name" <| fun _ ->
      let ctx = runWithConfig app
      try
        let data = readBytes "request-multipartmixed-twofiles.txt"
        let subject = sendRecv data
        Expect.stringContains subject "HTTP/1.1 200 OK" "Expecting 200 OK"
        Expect.stringContains subject "file1.txt" "Expecting response to contain file name"
      finally
        disposeContext ctx

    testCase "extracting messageId from form-data post" <| fun _ ->
      let ctx = runWithConfig app
      try
        let data = readBytes "request-binary-n-formdata.txt"
        let subject = sendRecv data
        Expect.stringContains subject "HTTP/1.1 200 OK" "Expecting 200 OK"
        Expect.stringContains subject "online sha1 hash of all files" "Expecting response to contain messageid"
      finally
        disposeContext ctx

    testCase "no host header" <| fun _ ->
      let ctx = runWithConfig app
      try
        let data = readBytes "request-no-host-header.txt"
        let subject = sendRecvRaw data
        Expect.stringContains subject "HTTP/1.1 400 Bad Request" "Expecting 400 Bad Request"
      finally
        disposeContext ctx

    testCase "bug 256" <| fun _ ->
      let ctx = runWithConfig app
      try
        let data = readBytes "request-hangs.txt"
        let subject = sendRecvRaw data
        Expect.stringContains subject "HTTP/1.1 404 Not Found" "Expecting 404 Not Found"
      finally
        disposeContext ctx
    ]

[<Tests>]
let testLineBuffer cfg =
  let longUri = String.replicate (cfg.bufferSize + 100) "A" 
  let runWithConfig = runWith cfg

  testList "test line buffer" [

    testCase "GET uri larger than line buffer length" <| fun _ ->
      let actual = runWithConfig (OK "response") |> req HttpMethod.GET longUri None
      Expect.equal actual "Line Too Long" "expecting data to be returned"
  ]

[<Tests>]
let testParseBoundary =

  let compare tuple =
    match tuple with
    | (contentType, expected) ->
      Expect.equal (parseBoundary contentType) expected "Parsed boundary does not match expected value"

  testList
    "test multipart boundary parsing"
    [ testCase "Matching boundaries"
      <| fun _ ->
           [ ("multipart/form-data; boundary=\"abc123 / + _,_.():=? as\"",
              "abc123 / + _,_.():=? as")
             ("multipart/form-data; boundary=/tkQKiFqMgZt:mHzua_JFrUFWHgNid",
              "/tkQKiFqMgZt:mHzua_JFrUFWHgNid")
             ("multipart/mixed; boundary=-idczlATz:FmvuIs'aHQSrGltky:Td",
              "-idczlATz:FmvuIs'aHQSrGltky:Td")
             ("multipart/form-data; boundary=99233d57-854a-4b17-905b-ae37970e8a39",
              "99233d57-854a-4b17-905b-ae37970e8a39")
             ("multipart/form-data; boundary=---------------------------19533183328386942351998832384",
              "---------------------------19533183328386942351998832384") ]
           |> List.map compare
           |> ignore

      testCase "Matching boundaries with charset defined"
      <| fun _ ->
           [ ("multipart/form-data; charset=utf8; boundary=\"abc123 / + _,_.():=? as\"",
              "abc123 / + _,_.():=? as")
             ("multipart/form-mixed; charset=utf8; boundary=/tkQKiFqMgZt:mHzua_JFrUFWHgNid",
              "/tkQKiFqMgZt:mHzua_JFrUFWHgNid")]
           |> List.map compare
           |> ignore

      testCase "Boundaries with spaces at the end"
      <| fun _ ->
           [ ("multipart/form-data; boundary=/tkQKiFqMgZt:mHzua_JFrUFWHgNi d  ",
              "/tkQKiFqMgZt:mHzua_JFrUFWHgNi d")
             ("multipart/mixed; boundary=\"------------020601 070403020003080 006 \"",
              "------------020601 070403020003080 006") ]
           |> List.map compare
           |> ignore

      testCase "Not matching boundaries"
      <| fun _ ->
           [
             ("multipart/form-data; boundary=unicorn🦄", "unicorn")
             ("multipart/form-data; boundary=%rfeo@", "")
             ("multipart/form-data; boundary=", "")]
           |> List.map compare
           |> ignore
      ]

[<Tests>]
let filePartSinkTests cfg =
  /// Build a minimal multipart/form-data body as a byte array.
  let buildMultipartBody (boundary: string) fileName mimeType (fileContent: byte[]) =
    let crlf = "\r\n"
    let header =
      sprintf "--%s%sContent-Disposition: form-data; name=\"file\"; filename=\"%s\"%sContent-Type: %s%s%s"
        boundary crlf fileName crlf mimeType crlf crlf
    let footer = sprintf "%s--%s--%s" crlf boundary crlf
    Array.concat
      [ Encoding.ASCII.GetBytes header
        fileContent
        Encoding.ASCII.GetBytes footer ]

  let makeMultipartContent boundary body =
    let content = new ByteArrayContent(body)
    content.Headers.TryAddWithoutValidation(
      "Content-Type", sprintf "multipart/form-data; boundary=%s" boundary) |> ignore
    content

  let webpart =
    request (fun r ->
      if r.files.Count = 1 then
        let f = r.files.[0]
        OK (sprintf "%s|%s|%s" f.fieldName f.fileName f.mimeType)
      else
        RequestErrors.BAD_REQUEST "unexpected file count")

  testList "file-part sink" [

    testCase "custom sink receives file bytes and onSuccess produces HttpUpload" <| fun _ ->
      let boundary     = "test-boundary-123"
      let fileName     = "hello.bin"
      let mimeType     = "application/octet-stream"
      let fileContent  = [| 10uy; 20uy; 30uy; 40uy; 50uy |]

      let mutable capturedBytes : byte[] = [||]
      let mutable successCalled = false
      let mutable errorCalled   = false

      let sink : FilePartSink = fun fieldName fn mt ->
        let ms = new MemoryStream()
        { stream    = ms
          onSuccess = fun () ->
            capturedBytes <- ms.ToArray()
            successCalled <- true
            { fieldName = fieldName; fileName = fn; mimeType = mt; tempFilePath = "" }
          onError   = fun () ->
            errorCalled <- true }

      let sinkConfig : SuaveConfig = { cfg with filePartSink = Some sink }
      let body = buildMultipartBody boundary fileName mimeType fileContent

      let actual = runWith sinkConfig webpart |> req HttpMethod.POST "/" (Some (makeMultipartContent boundary body))

      Expect.equal actual "file|hello.bin|application/octet-stream" "response should reflect upload metadata"
      Expect.isTrue  successCalled "onSuccess should have been called"
      Expect.isFalse errorCalled   "onError should not have been called"
      Expect.equal   capturedBytes fileContent "sink stream should contain the exact file bytes"

    testCase "custom sink onError is called for a file input left empty" <| fun _ ->
      let boundary    = "test-boundary-456"
      let fileName    = ""     // what a browser sends when no file is selected
      let mimeType    = "text/plain"
      let fileContent = [||]   // zero bytes

      let mutable errorCalled   = false
      let mutable successCalled = false

      let sink : FilePartSink = fun _fieldName _fn _mt ->
        let ms = new MemoryStream()
        { stream    = ms
          onSuccess = fun () ->
            successCalled <- true
            { fieldName = ""; fileName = ""; mimeType = ""; tempFilePath = "" }
          onError   = fun () ->
            errorCalled <- true }

      let sinkConfig : SuaveConfig = { cfg with filePartSink = Some sink }
      let body = buildMultipartBody boundary fileName mimeType fileContent

      // No upload: the server responds with the "unexpected file count" branch
      let _ = runWith sinkConfig webpart |> req HttpMethod.POST "/" (Some (makeMultipartContent boundary body))

      Expect.isTrue  errorCalled   "onError should have been called for empty part"
      Expect.isFalse successCalled "onSuccess should not have been called for empty part"

    testCase "custom sink onSuccess is called for an empty file that has a name" <| fun _ ->
      let mutable errorCalled = false
      let sink : FilePartSink = fun fieldName fn mt ->
        { stream    = new MemoryStream()
          onSuccess = fun () -> { fieldName = fieldName; fileName = fn; mimeType = mt; tempFilePath = "" }
          onError   = fun () -> errorCalled <- true }
      let body = buildMultipartBody "test-boundary-789" "empty.txt" "text/csv" [||]
      let actual =
        runWith { cfg with filePartSink = Some sink } webpart
        |> req HttpMethod.POST "/" (Some (makeMultipartContent "test-boundary-789" body))
      Expect.equal actual "file|empty.txt|text/csv" "the empty file is an upload"
      Expect.isFalse errorCalled "onError should not have been called"
  ]


[<Tests>]
let requestHeadParsingTests cfg =
  // Requests whose head is fully buffered are parsed synchronously from the pipe;
  // fragmented, oversized and body-carrying requests hand over to the streaming
  // parser. These tests drive both paths over a raw keep-alive connection.
  let ip, port =
    let binding = SuaveConfig.firstBinding cfg
    binding.socketBinding.ip,
    int binding.socketBinding.port

  let headerOrDash name (r : HttpRequest) =
    match r.header name with
    | Choice1Of2 v -> v
    | Choice2Of2 _ -> "-"

  let app =
    choose [
      path "/body" >=> request (fun r -> OK ("body:" + Encoding.UTF8.GetString r.rawForm))
      path "/parts" >=> request (fun r ->
        OK ("parts:" + String.concat ";" (r.multiPartFields |> Seq.map (fun (k, v) -> k + "=" + v))))
      path "/headers"
        >=> Writers.addHeader "content-type" "text/plain"
        >=> Writers.addHeader "X-Custom-Name" "custom value"
        >=> OK "headers"
      request (fun r ->
        OK (String.Join("|", [ r.rawMethod; r.path; r.rawQuery; headerOrDash "x-test" r; string r.headers.Count ])))
    ]

  let countOf (marker : string) (text : string) =
    let mutable count = 0
    let mutable index = text.IndexOf(marker, StringComparison.Ordinal)
    while index >= 0 do
      count <- count + 1
      index <- text.IndexOf(marker, index + marker.Length, StringComparison.Ordinal)
    count

  /// Send each chunk separately (with a pause so they arrive as separate reads)
  /// and collect the responses until `responses` complete ones have arrived.
  let exchange (chunks : string list) responses =
    use socket = new Socket(AddressFamily.InterNetwork, SocketType.Stream, ProtocolType.Tcp)
    socket.NoDelay <- true
    socket.ReceiveTimeout <- 5000
    socket.Connect(IPEndPoint(ip, port))
    for chunk in chunks do
      socket.Send(Encoding.ASCII.GetBytes chunk) |> ignore
      Threading.Thread.Sleep 30
    let received = StringBuilder()
    let buffer = Array.zeroCreate<byte> 4096
    let complete () =
      // Every response in these tests has a short body following its head.
      let text = received.ToString()
      countOf "HTTP/1.1 " text >= responses
      && text.EndsWith("\r\n", StringComparison.Ordinal) |> not
      && countOf "\r\n\r\n" text >= responses
    let mutable closed = false
    while not (complete ()) && not closed do
      let n = socket.Receive buffer
      if n = 0 then closed <- true
      else received.Append(Encoding.ASCII.GetString(buffer, 0, n)) |> ignore
    received.ToString()

  /// Send `data` in one write and collect everything until the server closes
  /// the connection (or the receive times out).
  let exchangeUntilClose (data : string) =
    use socket = new Socket(AddressFamily.InterNetwork, SocketType.Stream, ProtocolType.Tcp)
    socket.NoDelay <- true
    socket.ReceiveTimeout <- 5000
    socket.Connect(IPEndPoint(ip, port))
    socket.Send(Encoding.ASCII.GetBytes data) |> ignore
    let received = StringBuilder()
    let buffer = Array.zeroCreate<byte> 4096
    let mutable closed = false
    while not closed do
      let n = try socket.Receive buffer with :? SocketException -> 0
      if n = 0 then closed <- true
      else received.Append(Encoding.ASCII.GetString(buffer, 0, n)) |> ignore
    received.ToString()

  let withServer f =
    let ctx = runWith cfg app
    try f () finally disposeContext ctx

  let get path headers =
    sprintf "GET %s HTTP/1.1\r\nHost: localhost\r\n%s\r\n" path headers

  testList "request head parsing" [
    testCase "pipelined requests in one packet are answered in order" <| fun _ ->
      withServer (fun () ->
        let response = exchange [ get "/first?a=1" "X-Test: one\r\n" + get "/second" "X-Test: two\r\n" ] 2
        Expect.equal (countOf "HTTP/1.1 200 OK" response) 2 "Both requests are answered"
        let first = response.IndexOf("GET|/first|a=1|one|2", StringComparison.Ordinal)
        let second = response.IndexOf("GET|/second||two|2", StringComparison.Ordinal)
        Expect.isGreaterThanOrEqual first 0 "First request parsed"
        Expect.isGreaterThan second first "Second request parsed after the first")

    testCase "three pipelined requests in one packet are answered in order" <| fun _ ->
      withServer (fun () ->
        let response = exchange [ get "/one" "" + get "/two" "" + get "/three" "" ] 3
        Expect.equal (countOf "HTTP/1.1 200 OK" response) 3 "All three requests are answered"
        let one = response.IndexOf("GET|/one||-|1", StringComparison.Ordinal)
        let two = response.IndexOf("GET|/two||-|1", StringComparison.Ordinal)
        let three = response.IndexOf("GET|/three||-|1", StringComparison.Ordinal)
        Expect.isGreaterThanOrEqual one 0 "First request parsed"
        Expect.isGreaterThan two one "Second request answered after the first"
        Expect.isGreaterThan three two "Third request answered after the second")

    testCase "a pipelined Connection: close ends the connection after its response" <| fun _ ->
      withServer (fun () ->
        let response =
          exchangeUntilClose (get "/first" "" + get "/last" "Connection: close\r\n" + get "/ignored" "")
        Expect.equal (countOf "HTTP/1.1 200 OK" response) 2 "Requests up to the close are answered"
        let first = response.IndexOf("GET|/first||-|1", StringComparison.Ordinal)
        let last = response.IndexOf("GET|/last||-|2", StringComparison.Ordinal)
        Expect.isGreaterThanOrEqual first 0 "First request parsed"
        Expect.isGreaterThan last first "Closing request answered second"
        Expect.isFalse (response.Contains "/ignored") "Request after the close is not answered")

    testCase "a head split across reads is parsed once complete" <| fun _ ->
      withServer (fun () ->
        let response =
          exchange [ "GET /fr"; "agmented?q=2 HTTP/1.1\r\nHo"; "st: localhost\r\nX-Te"; "st: split\r\n"; "\r\n" ] 1
        Expect.stringContains response "GET|/fragmented|q=2|split|2" "Fragmented head parsed")

    testCase "header names are case-insensitive and values trimmed" <| fun _ ->
      withServer (fun () ->
        let response = exchange [ get "/trim" "x-TEST: \t padded value \t\r\nX-Other:\r\n" ] 1
        Expect.stringContains response "GET|/trim||padded value|3" "Trimmed value, empty header kept")

    testCase "a head larger than the line buffer is still parsed" <| fun _ ->
      withServer (fun () ->
        let filler = String.replicate 40 (sprintf "X-Filler: %s\r\n" (String.replicate 300 "f"))
        let response = exchange [ get "/large" (filler + "X-Test: big\r\n") + get "/after" "" ] 2
        Expect.stringContains response "GET|/large||big|42" "Large head parsed"
        Expect.stringContains response "GET|/after||-|1" "Following request parsed")

    testCase "a request body is read before the next pipelined request" <| fun _ ->
      withServer (fun () ->
        let post = "POST /body HTTP/1.1\r\nHost: localhost\r\nContent-Length: 5\r\n\r\nhello"
        let response = exchange [ post + get "/next" "X-Test: after-body\r\n" ] 2
        Expect.stringContains response "body:hello" "Body read"
        Expect.stringContains response "GET|/next||after-body|2" "Next request parsed")

    testCase "response header names keep canonical or given casing" <| fun _ ->
      withServer (fun () ->
        let response = exchange [ get "/headers" "" ] 1
        Expect.stringContains response "\r\nContent-Type: text/plain\r\n" "Known names use canonical casing"
        Expect.stringContains response "\r\nX-Custom-Name: custom value\r\n" "Other names are written as given")

    testCase "a malformed header is rejected with 400" <| fun _ ->
      withServer (fun () ->
        let response = exchange [ get "/bad" "no colon here\r\n" ] 1
        Expect.stringContains response "HTTP/1.1 400" "Malformed header rejected")

    // Request framing (RFC 9112 §6): anything a front proxy could read
    // differently is refused and the connection closed, so the bytes after it
    // are never parsed as another request.

    testCase "a chunked body is decoded before the next pipelined request" <| fun _ ->
      withServer (fun () ->
        let post =
          "POST /body HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\n"
          + "5;name=value\r\nhello\r\n6\r\n world\r\n0\r\nX-Trailer: t\r\n\r\n"
        let response = exchange [ post + get "/next" "X-Test: after-chunked\r\n" ] 2
        Expect.stringContains response "body:hello world" "Chunked body decoded"
        Expect.stringContains response "GET|/next||after-chunked|2" "Next request parsed")

    testCase "a chunked body split across reads is decoded" <| fun _ ->
      withServer (fun () ->
        let response =
          exchange [ "POST /body HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: Chunked\r\n\r\n3\r\nab"; "c\r\n"; "0\r\n\r\n" ] 1
        Expect.stringContains response "body:abc" "Chunked body decoded")

    testCase "Transfer-Encoding with Content-Length is refused" <| fun _ ->
      withServer (fun () ->
        let response =
          exchangeUntilClose
            ("POST /body HTTP/1.1\r\nHost: localhost\r\nContent-Length: 5\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n"
             + get "/smuggled" "")
        Expect.stringContains response "HTTP/1.1 400" "Ambiguous framing rejected"
        Expect.isFalse (response.Contains "/smuggled") "Bytes after it are not parsed as a request")

    testCase "an unsupported Transfer-Encoding is refused with 501" <| fun _ ->
      withServer (fun () ->
        let response =
          exchangeUntilClose "POST /body HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: gzip, chunked\r\n\r\n0\r\n\r\n"
        Expect.stringContains response "HTTP/1.1 501" "Unsupported coding rejected")

    testCase "Transfer-Encoding in an HTTP/1.0 request is refused" <| fun _ ->
      withServer (fun () ->
        let response =
          exchangeUntilClose "POST /body HTTP/1.0\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n"
        Expect.stringContains response "HTTP/1.1 400" "HTTP/1.0 Transfer-Encoding rejected")

    testCase "a malformed chunk size is refused" <| fun _ ->
      withServer (fun () ->
        let response =
          exchangeUntilClose "POST /body HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\n-5\r\nhello\r\n0\r\n\r\n"
        Expect.stringContains response "HTTP/1.1 400" "Bad chunk size rejected")

    testCase "a malformed or conflicting Content-Length is refused" <| fun _ ->
      withServer (fun () ->
        for contentLength in [ "Content-Length: +5"; "Content-Length: -1"; "Content-Length: 5x"
                               "Content-Length: 5, 6"; "Content-Length: 5\r\nContent-Length: 6" ] do
          let response =
            exchangeUntilClose
              (sprintf "POST /body HTTP/1.1\r\nHost: localhost\r\n%s\r\n\r\nhello" contentLength + get "/smuggled" "")
          Expect.stringContains response "HTTP/1.1 400" (sprintf "%s rejected" contentLength)
          Expect.isFalse (response.Contains "/smuggled") (sprintf "%s: nothing parsed after it" contentLength))

    testCase "repeated equal Content-Length values are accepted" <| fun _ ->
      withServer (fun () ->
        let post = "POST /body HTTP/1.1\r\nHost: localhost\r\nContent-Length: 5, 5\r\nContent-Length: 5\r\n\r\nhello"
        let response = exchange [ post ] 1
        Expect.stringContains response "body:hello" "Body read")

    testCase "a Content-Length over maxContentLength is refused without 100 Continue" <| fun _ ->
      withServer (fun () ->
        let response =
          exchangeUntilClose
            (sprintf "POST /body HTTP/1.1\r\nHost: localhost\r\nExpect: 100-continue\r\nContent-Length: %d\r\n\r\n" Int32.MaxValue)
        Expect.stringContains response "HTTP/1.1 413" "Oversized body refused"
        Expect.isFalse (response.Contains "100 Continue") "No 100 Continue before refusing")

    testCase "Expect: 100-continue is matched case-insensitively" <| fun _ ->
      withServer (fun () ->
        let response =
          exchange [ "POST /body HTTP/1.1\r\nHost: localhost\r\nExpect: 100-Continue\r\nContent-Length: 5\r\n\r\n"; "hello" ] 2
        Expect.stringContains response "HTTP/1.1 100 Continue" "100 Continue sent"
        Expect.stringContains response "body:hello" "Body read")

    testCase "whitespace before a header colon is refused" <| fun _ ->
      withServer (fun () ->
        let response = exchangeUntilClose "POST /body HTTP/1.1\r\nHost: localhost\r\nContent-Length : 5\r\n\r\nhello"
        Expect.stringContains response "HTTP/1.1 400" "Space before colon rejected")

    testCase "a folded header line is refused" <| fun _ ->
      withServer (fun () ->
        let response = exchangeUntilClose (get "/fold" "X-Test: one\r\n two\r\n")
        Expect.stringContains response "HTTP/1.1 400" "obs-fold rejected")

    testCase "headers larger than maxRequestHeaderBytes are refused with 431" <| fun _ ->
      withServer (fun () ->
        let filler = String.replicate 70 (sprintf "X-Filler: %s\r\n" (String.replicate 1000 "f"))
        let response = exchangeUntilClose (get "/huge" filler)
        Expect.stringContains response "HTTP/1.1 431 Request Header Fields Too Large" "Oversized headers rejected")

    testCase "a multipart body longer than its Content-Length is refused" <| fun _ ->
      withServer (fun () ->
        let body = "--b\r\nContent-Disposition: form-data; name=\"f\"\r\n\r\n" + String.replicate 1000 "x" + "\r\n--b--\r\n"
        let response =
          exchangeUntilClose
            ("POST /parts HTTP/1.1\r\nHost: localhost\r\nContent-Type: multipart/form-data; boundary=b\r\nContent-Length: 100\r\n\r\n" + body)
        Expect.stringContains response "HTTP/1.1 400" "Overlong multipart rejected"
        Expect.isFalse (response.Contains "parts:") "Web part not run")

    testCase "a multipart epilogue is skipped before the next pipelined request" <| fun _ ->
      withServer (fun () ->
        // The closing delimiter need not be followed by CRLF; an epilogue may follow it.
        let body = "--b\r\nContent-Disposition: form-data; name=\"f\"\r\n\r\nvalue\r\n--b--epilogue"
        let post =
          sprintf "POST /parts HTTP/1.1\r\nHost: localhost\r\nContent-Type: multipart/form-data; boundary=b\r\nContent-Length: %d\r\n\r\n%s" body.Length body
        let response = exchange [ post + get "/next" "X-Test: after-multipart\r\n" ] 2
        Expect.stringContains response "parts:f=value" "Multipart parsed"
        Expect.stringContains response "GET|/next||after-multipart|2" "Next request parsed")

    testCase "a chunked multipart body is refused with 411" <| fun _ ->
      withServer (fun () ->
        let response =
          exchangeUntilClose
            "POST /parts HTTP/1.1\r\nHost: localhost\r\nContent-Type: multipart/form-data; boundary=b\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n"
        Expect.stringContains response "HTTP/1.1 411" "Chunked multipart rejected")
  ]

[<Tests>]
let requestDeadlineTests cfg =
  let ip, port =
    let binding = SuaveConfig.firstBinding cfg
    binding.socketBinding.ip,
    int binding.socketBinding.port

  /// Connect, send `data`, and return how long the server took to close the
  /// connection (or 10 s if it did not), with what it sent.
  let timeToClose (data : string) =
    use socket = new Socket(AddressFamily.InterNetwork, SocketType.Stream, ProtocolType.Tcp)
    socket.ReceiveTimeout <- 10000
    socket.Connect(IPEndPoint(ip, port))
    if data.Length > 0 then socket.Send(Encoding.ASCII.GetBytes data) |> ignore
    let watch = Diagnostics.Stopwatch.StartNew()
    let received = StringBuilder()
    let buffer = Array.zeroCreate<byte> 4096
    let mutable closed = false
    while not closed do
      let n = try socket.Receive buffer with :? SocketException -> 0
      if n = 0 then closed <- true
      else received.Append(Encoding.ASCII.GetString(buffer, 0, n)) |> ignore
    watch.Elapsed, received.ToString()

  /// Run `f` on a running server with the process-wide timeouts set to 1 s.
  let withShortTimeouts f =
    let keepAlive, head = Globals.keepAliveTimeout, Globals.requestHeadTimeout
    Globals.keepAliveTimeout <- TimeSpan.FromSeconds 1.
    Globals.requestHeadTimeout <- TimeSpan.FromSeconds 1.
    let ctx = runWith cfg (Successful.OK "ok")
    try f ()
    finally
      disposeContext ctx
      Globals.keepAliveTimeout <- keepAlive
      Globals.requestHeadTimeout <- head

  testSequenced <| testList "request head deadlines" [
    testCase "an idle connection is closed after keepAliveTimeout" <| fun _ ->
      withShortTimeouts (fun () ->
        let elapsed, received = timeToClose ""
        Expect.isLessThan elapsed (TimeSpan.FromSeconds 5.) "Idle connection closed"
        Expect.equal received "" "Nothing sent")

    testCase "a connection that never finishes its head is closed after requestHeadTimeout" <| fun _ ->
      withShortTimeouts (fun () ->
        let elapsed, received = timeToClose "GET / HTTP/1.1\r\nHost: localhost\r\nX-Slow: "
        Expect.isLessThan elapsed (TimeSpan.FromSeconds 5.) "Trickling head closed"
        Expect.equal received "" "Nothing sent")

    testCase "a keep-alive connection is closed once idle after its response" <| fun _ ->
      withShortTimeouts (fun () ->
        let elapsed, received = timeToClose "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"
        Expect.stringContains received "HTTP/1.1 200 OK" "Request answered"
        Expect.isLessThan elapsed (TimeSpan.FromSeconds 5.) "Then closed when idle")

    testCase "a body slower than requestHeadTimeout is not cut off" <| fun _ ->
      withShortTimeouts (fun () ->
        use socket = new Socket(AddressFamily.InterNetwork, SocketType.Stream, ProtocolType.Tcp)
        socket.ReceiveTimeout <- 10000
        socket.Connect(IPEndPoint(ip, port))
        socket.Send(Encoding.ASCII.GetBytes "POST / HTTP/1.1\r\nHost: localhost\r\nContent-Length: 4\r\n\r\nab") |> ignore
        Threading.Thread.Sleep 2500
        socket.Send(Encoding.ASCII.GetBytes "cd") |> ignore
        let buffer = Array.zeroCreate<byte> 4096
        let n = socket.Receive buffer
        Expect.stringContains (Encoding.ASCII.GetString(buffer, 0, n)) "HTTP/1.1 200 OK" "Body completed after the head deadline")
  ]

[<Tests>]
let requestBodyDeadlineAndConnectionLimitTests cfg =
  let ip, port =
    let binding = SuaveConfig.firstBinding cfg
    binding.socketBinding.ip,
    int binding.socketBinding.port

  let connect () =
    let socket = new Socket(AddressFamily.InterNetwork, SocketType.Stream, ProtocolType.Tcp)
    socket.ReceiveTimeout <- 10000
    socket.Connect(IPEndPoint(ip, port))
    socket

  let send (socket : Socket) (data : string) = socket.Send(Encoding.ASCII.GetBytes data) |> ignore

  /// Everything the server sends until it closes the connection, and how long that took.
  let readToClose (socket : Socket) =
    let watch = Diagnostics.Stopwatch.StartNew()
    let received = StringBuilder()
    let buffer = Array.zeroCreate<byte> 4096
    let mutable closed = false
    while not closed do
      let n = try socket.Receive buffer with :? SocketException -> 0
      if n = 0 then closed <- true
      else received.Append(Encoding.ASCII.GetString(buffer, 0, n)) |> ignore
    watch.Elapsed, received.ToString()

  /// Run `f` on a server started after the body settings and connection limit
  /// are set, restoring them afterwards.
  let withSettings (bodyTimeout : TimeSpan) (rate : int) (connections : int) f =
    let saved = Globals.requestBodyTimeout, Globals.minRequestBodyDataRate, Globals.maxConnections
    Globals.requestBodyTimeout <- bodyTimeout
    Globals.minRequestBodyDataRate <- rate
    Globals.maxConnections <- connections
    let ctx = runWith cfg (request (fun r -> Successful.OK (sprintf "got %d" r.rawForm.Length)))
    try f ()
    finally
      disposeContext ctx
      let timeout, rate, limit = saved
      Globals.requestBodyTimeout <- timeout
      Globals.minRequestBodyDataRate <- rate
      Globals.maxConnections <- limit

  testSequenced <| testList "request body deadlines and connection limit" [
    testCase "a body that stops arriving is closed after requestBodyTimeout" <| fun _ ->
      withSettings (TimeSpan.FromSeconds 1.) 240 0 (fun () ->
        use socket = connect ()
        send socket "POST / HTTP/1.1\r\nHost: localhost\r\nContent-Length: 1000\r\n\r\nsome"
        let elapsed, received = readToClose socket
        Expect.isLessThan elapsed (TimeSpan.FromSeconds 5.) "Stalled body closed"
        Expect.equal received "" "Nothing sent")

    testCase "a body arriving above minRequestBodyDataRate may take longer than requestBodyTimeout" <| fun _ ->
      withSettings (TimeSpan.FromSeconds 1.) 100 0 (fun () ->
        use socket = connect ()
        send socket "POST / HTTP/1.1\r\nHost: localhost\r\nContent-Length: 500\r\nConnection: close\r\n\r\n"
        for _ in 1 .. 5 do
          send socket (String('x', 100))
          Threading.Thread.Sleep 500
        let _, received = readToClose socket
        Expect.stringContains received "got 500" "Body completed after 2.5 s at 200 bytes/s")

    testCase "with no minimum rate requestBodyTimeout bounds the whole body" <| fun _ ->
      withSettings (TimeSpan.FromSeconds 1.) 0 0 (fun () ->
        use socket = connect ()
        send socket "POST / HTTP/1.1\r\nHost: localhost\r\nContent-Length: 1000\r\n\r\n"
        let watch = Diagnostics.Stopwatch.StartNew()
        let mutable sending = true
        while sending && watch.Elapsed < TimeSpan.FromSeconds 6. do
          try
            send socket (String('x', 10))
            Threading.Thread.Sleep 200
          with _ -> sending <- false
        let _, received = readToClose socket
        Expect.isLessThan watch.Elapsed (TimeSpan.FromSeconds 6.) "Closed while the body was still arriving"
        Expect.equal received "" "Nothing sent")

    testCase "maxConnections holds further clients until a connection closes" <| fun _ ->
      withSettings Threading.Timeout.InfiniteTimeSpan 240 2 (fun () ->
        use first = connect ()
        use second = connect ()
        send first "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"
        send second "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"
        let buffer = Array.zeroCreate<byte> 4096
        for socket in [ first; second ] do
          let n = socket.Receive buffer
          Expect.stringContains (Encoding.ASCII.GetString(buffer, 0, n)) "200 OK" "Served within the limit"
        // Both stay open (keep-alive), so a third client is not accepted yet.
        use third = connect ()
        send third "GET / HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
        third.ReceiveTimeout <- 1500
        let waited =
          try third.Receive buffer |> ignore; false
          with :? SocketException -> true
        Expect.isTrue waited "Third client waits while two connections are open"
        first.Close()
        third.ReceiveTimeout <- 10000
        let _, received = readToClose third
        Expect.stringContains received "200 OK" "Third client served once a connection closed")
  ]