open! Core

module Url = struct
  include Validated.Make (struct
      include String

      let here = [%here]

      let validate =
        Validate.protect (fun url ->
          Validate.all
            [ Validate.booltest
                (fun uri ->
                  List.mem
                    [ Some "https"; Some "http" ]
                    (Uri.scheme uri)
                    ~equal:[%equal: string option])
                ~if_false:"url must use http or https"
            ; Validate.booltest
                (fun uri -> Option.exists (Uri.host uri) ~f:(Fn.non String.is_empty))
                ~if_false:"url must have a host"
            ; Validate.booltest
                (fun uri -> Option.is_none (Uri.userinfo uri))
                ~if_false:"url must not contain credentials"
            ; Validate.booltest
                (fun uri -> Option.is_none (Uri.fragment uri))
                ~if_false:"url must not have a fragment"
            ]
            (Uri.of_string url))
      ;;
    end)

  let to_uri t = Uri.of_string (raw t)
end

module Model =
  (val String_id.make
         ~caller_identity:
           (Bin_prot.Shape.Uuid.of_string "2127bc4c-d068-42b8-8d87-9189aa179d5b")
         ~module_name:"Model_endpoint.Model"
         ~include_default_validation:true
         ())

module Timeout = Validated.Make (struct
    include Time_ns.Span

    let here = [%here]
    let validate = Time_ns.Span.validate_positive
  end)

let default_timeout = Timeout.create_exn (Time_ns.Span.of_int_sec 120)
