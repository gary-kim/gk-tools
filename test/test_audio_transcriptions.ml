open! Core
open! Async

let%expect_test "transcription preserves binary audio in the multipart upload" =
  let handler ~body _ request =
    let headers = Cohttp.Request.headers request in
    let boundary =
      Cohttp.Header.get headers "content-type"
      |> Option.value_exn
      |> String.chop_prefix_exn ~prefix:"multipart/form-data; boundary="
    in
    let%bind body = Cohttp_async.Body.to_string body in
    print_s
      [%message
        ""
          ~meth:(Cohttp.Request.meth request : Cohttp.Code.meth)
          ~path:(Uri.path (Cohttp.Request.uri request) : string)
          ~auth:(Cohttp.Header.get headers "authorization" : string option)];
    String.substr_replace_all body ~pattern:boundary ~with_:"BOUNDARY"
    |> String.Search_pattern.split_on (String.Search_pattern.create "\r\n")
    |> [%sexp_of: string list]
    |> print_s;
    Cohttp_async.Server.respond_string
      {|{"text":"OpenCode","languages":[{"code":"en"}],
         "logprobs":[{"token":"Open","bytes":[79,112,101,110],"logprob":-0.25}],
         "usage":{"type":"tokens","input_tokens":3,"output_tokens":2,"total_tokens":5,
                  "input_token_details":{"audio_tokens":2,"text_tokens":1}}}|}
  in
  let duration ~body _ _ =
    let%bind _ = Cohttp_async.Body.to_string body in
    Cohttp_async.Server.respond_string
      {|{"text":"Hello","usage":{"type":"duration","seconds":1.5}}|}
  in
  let%bind () =
    Test_server.with_handlers [ handler; duration ] ~f:(fun port ->
      let settings =
        Gk_tools_helpers.Audio_transcriptions.Settings.t_of_sexp
          (Sexp.of_string
             [%string
               {|((url http://127.0.0.1:%{port#Int}/v1/audio/transcriptions)
                  (token (literal test-secret)) (model speech-alias))|}])
      in
      let%bind client =
        Gk_tools_helpers.Audio_transcriptions.create settings >>| Or_error.ok_exn
      in
      let transcribe ?prompt audio =
        let%map result =
          Gk_tools_helpers.Audio_transcriptions.transcribe
            client
            ?prompt
            ~format:Wav
            audio
        in
        print_s
          [%sexp (result : Gk_tools_helpers.Audio_transcriptions.Response.t Or_error.t)]
      in
      let%bind () =
        transcribe ~prompt:(String.Utf8.of_string "OpenCode, OxCaml") "RIFF\000\255\r\n"
      in
      transcribe "RIFF")
  in
  [%expect
    {|
    ((meth POST) (path /v1/audio/transcriptions) (auth ("Bearer test-secret")))
    (--BOUNDARY "Content-Disposition: form-data; name=\"model\"" "" speech-alias
     --BOUNDARY "Content-Disposition: form-data; name=\"prompt\"" ""
     "OpenCode, OxCaml" --BOUNDARY
     "Content-Disposition: form-data; name=\"file\"; filename=\"audio.wav\""
     "Content-Type: audio/wav" "" "RIFF\000\255" "" --BOUNDARY-- "")
    (Ok
     ((text OpenCode) (languages ((((code en)))))
      (logprobs
       ((((token (Open)) (bytes ((79 112 101 110))) (logprob (-0.25))))))
      (usage
       ((Tokens
         ((input_tokens 3) (output_tokens 2) (total_tokens 5)
          (input_token_details (((audio_tokens (2)) (text_tokens (1)))))))))))
    (Ok
     ((text Hello) (languages ()) (logprobs ())
      (usage ((Duration ((seconds 1.5)))))))
    |}];
  return ()
;;
