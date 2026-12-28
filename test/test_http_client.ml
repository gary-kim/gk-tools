open! Core
open! Async

let%expect_test "HTTP errors redact before truncation and HEAD responses have no body" =
  let token = String.make 2048 'x' in
  let handler ~body _ request =
    let%bind _ = Cohttp_async.Body.to_string body in
    match Cohttp.Request.meth request with
    | `HEAD ->
      Cohttp_async.Server.respond_string
        ~headers:(Cohttp.Header.init_with "Content-Length" "4096")
        ""
    | _ ->
      let body =
        Pipe.create_reader ~close_on_exception:true (fun writer ->
          let%bind () = Pipe.write writer ("begin " ^ token) in
          let%bind () = Clock_ns.after (Time_ns.Span.of_int_ms 10) in
          Pipe.write writer " end")
      in
      Cohttp_async.Server.respond_with_pipe ~code:`Bad_request body
  in
  let%bind () =
    Test_server.with_server handler ~f:(fun port ->
      let request meth =
        Gk_tools_helpers.Http_client.request
          ~redact:(String.substr_replace_all ~pattern:token ~with_:"[REDACTED]")
          ~meth
          ~headers:[]
          ~timeout:(Time_ns.Span.of_int_sec 1)
          (Uri.of_string [%string "http://127.0.0.1:%{port#Int}/"])
      in
      let%bind error = request Get in
      let%map head = request Head in
      print_s
        [%message
          ""
            ~error_body_read:
              (Result.is_error error
               && Option.exists (Result.error error) ~f:(fun error ->
                 String.is_substring
                   (Error.to_string_hum error)
                   ~substring:"begin [REDACTED] end")
               : bool)
            (head : string Or_error.t)])
  in
  [%expect {| ((error_body_read true) (head (Ok ""))) |}];
  return ()
;;

let%expect_test "URL credentials need a password and requests need an explicit host" =
  let handler ~body:_ _ request =
    Cohttp.Header.get_multi (Cohttp.Request.headers request) "Authorization"
    |> List.map ~f:Cohttp.Auth.credential_of_string
    |> [%sexp_of: Cohttp.Auth.credential list]
    |> Sexp.to_string
    |> Cohttp_async.Server.respond_string
  in
  let%bind () =
    Test_server.with_server handler ~f:(fun port ->
      let request ?(headers = []) prefix =
        let%map result =
          Gk_tools_helpers.Http_client.request
            ~meth:Get
            ~headers
            ~timeout:(Time_ns.Span.of_int_sec 1)
            (Uri.of_string [%string "%{prefix}127.0.0.1:%{port#Int}/"])
        in
        print_s [%message prefix (result : string Or_error.t)]
      in
      let%bind () =
        Deferred.List.iter
          ~how:`Sequential
          [ "http://user@"; "http://user:@"; "http://user:pass@"; "http:/"; "http:///" ]
          ~f:request
      in
      let override =
        Gk_tools_helpers.Http_client.basic_auth_header
          ~username:"cli"
          ~password:"abc\000def"
      in
      request ~headers:[ override ] "http://user:pass@")
  in
  [%expect
    {|
    (http://user@ (result (Ok "()")))
    (http://user:@ (result (Ok "((Basic(user\"\")))")))
    (http://user:pass@ (result (Ok "((Basic(user pass)))")))
    (http:/
     (result
      (Error
       ("URL must use http or https and have a host" (scheme (http)) (host ())))))
    (http:///
     (result
      (Error
       ("URL must use http or https and have a host" (scheme (http)) (host (""))))))
    (http://user:pass@ (result (Ok "((Basic(cli\"abc\\000def\")))")))
    |}];
  return ()
;;
