open! Core
open! Async
open Deferred.Or_error.Let_syntax
open Jsonaf.Export

let max_message_bytes = 100_000

module Message = struct
  module Message_id = struct
    module Cfws = struct
      type t =
        | Outside
        | Comment of int
        | Quoted_pair of int

      let drop text =
        let offset =
          String.foldi_until
            text
            ~init:Outside
            ~f:(fun index state char ->
              match state, char with
              | Outside, '(' -> Continue (Comment 1)
              | Outside, char when Char.is_whitespace char -> Continue Outside
              | Outside, _ -> Stop index
              | Comment depth, '\\' -> Continue (Quoted_pair depth)
              | Comment depth, '(' -> Continue (Comment (depth + 1))
              | Comment 1, ')' -> Continue Outside
              | Comment depth, ')' -> Continue (Comment (depth - 1))
              | Comment _, _ -> Continue state
              | Quoted_pair depth, _ -> Continue (Comment depth))
            ~finish:(fun index _ -> index)
        in
        String.drop_prefix text offset
      ;;
    end

    let of_header value =
      let parsed =
        let%bind.Option _, rest = String.lsplit2 (Cfws.drop value) ~on:'<' in
        let rest = Cfws.drop rest in
        let id =
          String.lsplit2 rest ~on:'>'
          |> Option.value_map ~default:rest ~f:fst
          |> String.filter ~f:(fun char ->
            not (Char.equal char ' ' || Char.equal char '\t'))
        in
        Option.some_if (not (String.is_empty id)) id
      in
      Option.value parsed ~default:value
    ;;
  end

  module Content = struct
    type t =
      { text : String.Utf8.t
      ; attachment_tool : (Gk_tools_helpers.Llm_completions.Tool.t[@sexp.opaque]) option
      }
    [@@deriving sexp_of]
  end

  type 'source t =
    { source : 'source
    ; subject : string option
    ; message_id : string option
    ; content : Content.t Or_error.t
    }
  [@@deriving sexp_of]

  let mbox_separator =
    lazy (Re.compile Re.(seq [ bol; str "From "; rep notnl; char '\n' ]))
  ;;

  let is_continuation line =
    String.is_prefix line ~prefix:" " || String.is_prefix line ~prefix:"\t"
  ;;

  let unfolded_headers raw =
    String.split_lines raw
    |> List.take_while ~f:(Fn.non String.is_empty)
    |> List.group ~break:(fun _ next -> not (is_continuation next))
    |> List.map ~f:(String.concat ~sep:"")
  ;;

  let header headers ~name =
    List.find_map headers ~f:(fun line ->
      let%bind.Option key, value = String.lsplit2 line ~on:':' in
      Option.some_if (String.Caseless.equal (String.strip key) name) (String.strip value))
  ;;

  let of_raw ~source ~attachment_tool raw =
    let headers = unfolded_headers raw in
    let subject =
      header headers ~name:"Subject"
      |> Option.map ~f:(fun subject ->
        Email_message_kernel.Headers.Encoded_word.decode
          ~charsets:[ `Utf8; `Ascii ]
          subject
        |> Result.ok
        |> Option.value ~default:subject)
    in
    let message_id =
      header headers ~name:"Message-ID" |> Option.map ~f:Message_id.of_header
    in
    let rec sections ?container_headers email =
      let open Or_error.Let_syntax in
      let module Email = Email_message_kernel in
      let module Media_type = Email.Private.Media_type in
      let headers = Email.headers email in
      let parent = Option.bind container_headers ~f:Media_type.from_headers in
      let%bind media_type =
        Option.value_map
          (Email.Headers.last headers "Content-Type")
          ~default:(Ok (Media_type.default ?parent ()))
          ~f:(fun content_type ->
            Media_type.from_headers headers
            |> Or_error.of_option_lazy_sexp
                 ~error:[%lazy_message "invalid Content-Type" (content_type : string)])
      in
      let content_type =
        Email.Headers.last headers "Content-Type"
        |> Option.value
             ~default:
               [%string
                 "%{Media_type.mime_type media_type}/%{Media_type.mime_subtype \
                  media_type}"]
      in
      let is_text =
        Media_type.is_text media_type
        && List.mem
             [ "plain"; "html" ]
             (Media_type.mime_subtype media_type)
             ~equal:String.Caseless.equal
      in
      match
        Email_message_kernel.Simple.Content.content_disposition
          (Email_message_kernel.Simple.Content.of_email email)
      with
      | `Attachment name ->
        [%log.debug "omitting attachment content" (name : string) (content_type : string)];
        Ok [ [%string "Attachment (contents omitted): %{name}; %{content_type}"] ]
      | `Inline when (not is_text) && not (Media_type.is_multipart media_type) -> Ok []
      | `Inline ->
        let%bind content = Email_message_kernel.Content.parse ?container_headers email in
        (match content with
         | Multipart { parts; container_headers; _ } ->
           List.map parts ~f:(sections ~container_headers)
           |> Or_error.all
           |> Or_error.map ~f:List.concat
         | Message _ -> Ok []
         | Data data ->
           if is_text
           then
             Email_message_kernel.Octet_stream.decode data
             |> Or_error.of_option ~error:(Error.of_string "could not decode email text")
             |> Or_error.map ~f:(fun body ->
               [ Email_message_kernel.Bigstring_shared.to_string body ])
           else Ok [])
    in
    let content =
      let%bind.Or_error body, attachment_tool =
        Or_error.try_with_join (fun () ->
          let email = Email_message_kernel.of_string raw in
          let%map.Or_error body = sections email in
          let tool = attachment_tool ~message_id email in
          body, tool)
        |> Or_error.tag_s
             ~tag:
               [%message
                 "could not prepare email"
                   (subject : string option)
                   (message_id : string option)]
      in
      let raw_headers =
        String.split_lines raw
        |> List.take_while ~f:(Fn.non String.is_empty)
        |> String.concat ~sep:"\n"
      in
      let body = String.concat body ~sep:"\n\n" in
      let text = String.Utf8.sanitize [%string "%{raw_headers}\n\n%{body}"] in
      [%log.debug
        "prepared email"
          (subject : string option)
          (message_id : string option)
          ~raw_bytes:(String.length raw : int)
          ~prepared_bytes:(String.length (String.Utf8.to_string text) : int)];
      let%map.Or_error () =
        Result.ok_if_true
          (String.length (String.Utf8.to_string text) <= max_message_bytes)
          ~error:
            (Error.create_s
               [%message
                 "email text is too large to classify"
                   (subject : string option)
                   (message_id : string option)
                   ~bytes:(String.length (String.Utf8.to_string text) : int)
                   (max_message_bytes : int)])
      in
      { Content.text; attachment_tool }
    in
    { source; subject; message_id; content }
  ;;

  let list_of_pipe input =
    let attachment_tool ~message_id _ =
      Option.map message_id ~f:(fun message_id -> Mail_attachment.of_notmuch ~message_id)
    in
    (if String.is_prefix input ~prefix:"From "
     then
       Re.split_delim (force mbox_separator) input
       |> List.filter ~f:(Fn.non String.is_empty)
     else [ input ])
    |> List.map ~f:(of_raw ~source:() ~attachment_tool)
  ;;

  let of_imap ~uid raw =
    of_raw
      ~source:uid
      ~attachment_tool:(fun ~message_id:_ -> Mail_attachment.of_email)
      raw
  ;;
end

module Target = struct
  type t =
    | No_match
    | Folder of Mail_folder.t
  [@@deriving sexp_of]
end

module Decision = struct
  module Utf8 = struct
    include String.Utf8
    include functor Jsonaf.Jsonafable.Of_stringable
  end

  type t =
    { target : Target.t
    ; reason : Utf8.t
    }
  [@@deriving sexp_of]

  module Wire = struct
    type t =
      { target_folder : string option
      ; reason : Utf8.t
      }
    [@@deriving of_jsonaf]
  end

  let of_response ~destinations (response : Gk_tools_helpers.Llm_completions.Response.t) =
    let open Or_error.Let_syntax in
    let%bind wire =
      Jsonaf.parse (String.Utf8.to_string response.content)
      |> Or_error.bind ~f:(fun json ->
        Or_error.try_with (fun () -> Wire.t_of_jsonaf json))
      |> Or_error.tag ~tag:"invalid mail classification JSON"
    in
    let%map target =
      Option.value_map wire.target_folder ~default:(Ok Target.No_match) ~f:(fun name ->
        Nonempty_list.find
          destinations
          ~f:(fun (destination : Config.Classify_mail_settings.Destination.t) ->
            String.equal (Mail_folder.to_string destination.folder) name)
        |> Or_error.of_option_lazy_sexp
             ~error:[%lazy_message "LLM returned an unknown folder" (name : string)]
        |> Or_error.map ~f:(fun destination -> Target.Folder destination.folder))
    in
    { target; reason = wire.reason }
  ;;
end

module Classification = struct
  type t =
    { subject : string option
    ; message_id : string option
    ; target_folder : Mail_folder.t option
    ; reason : String.Utf8.t
    }
  [@@deriving sexp_of]

  let of_decision ~subject ~message_id (decision : Decision.t) =
    { subject
    ; message_id
    ; target_folder =
        (match decision.target with
         | No_match -> None
         | Folder folder -> Some folder)
    ; reason = decision.reason
    }
  ;;
end

module Maildir = struct
  let mbsync_uid = lazy (Re.compile Re.(seq [ str ",U="; rep1 digit ]))

  let of_folder folder =
    Or_error.try_with (fun () ->
      Mail_folder.to_string folder |> File_path.Relative.of_string)
  ;;

  let folder_dir file =
    Option.bind (File_path.Absolute.dirname file) ~f:File_path.Absolute.dirname
  ;;

  let account_root ~folder ~files =
    let roots =
      Nonempty_list.filter_map files ~f:(fun file ->
        Option.bind (folder_dir file) ~f:(File_path.Absolute.chop_suffix ~suffix:folder))
    in
    List.all_equal roots ~equal:File_path.Absolute.equal
    |> Or_error.of_option_lazy_sexp
         ~error:
           [%lazy_message
             "selected email's files don't give one account root for the folder"
               (folder : File_path.Relative.t)
               (files : File_path.Absolute.t Nonempty_list.t)
               ~roots:
                 (List.dedup_and_sort roots ~compare:File_path.Absolute.compare
                  : File_path.Absolute.t list)]
  ;;

  let message_files ~dir message_id =
    let%bind output =
      Gk_tools_helpers.Logged_process.run
        ~prog:"notmuch"
        ~args:
          [ "search"
          ; "--output=files"
          ; "--exclude=false"
          ; Notmuch_query.of_message_id message_id
          ]
        ()
    in
    let%map files =
      Or_error.try_with (fun () ->
        String.split_lines output |> List.map ~f:File_path.Absolute.of_string)
      |> Deferred.return
    in
    List.filter files ~f:(fun file ->
      Option.exists (folder_dir file) ~f:(File_path.Absolute.equal dir))
  ;;

  let move ~destination_dir file =
    Deferred.Or_error.try_with ~extract_exn:true (fun () ->
      let name =
        File_path.Absolute.basename_exn file
        |> File_path.Part.to_string
        |> Re.replace_string (force mbsync_uid) ~by:""
        |> File_path.Part.of_string
      in
      let destination =
        File_path.Absolute.append_part
          (File_path.Absolute.append destination_dir (File_path.Relative.of_string "cur"))
          name
      in
      let src = File_path.Absolute.to_string file
      and dst = File_path.Absolute.to_string destination in
      In_thread.syscall_exn ~name:"renameat2" (fun () ->
        let dir = Posixat.at_fdcwd () in
        Posixat.renameat2
          ~olddir:dir
          ~oldpath:src
          ~newdir:dir
          ~newpath:dst
          ~flags:[ RENAME_NOREPLACE ]))
  ;;
end

let configured_settings () =
  let%bind config = Config.load_default () in
  let%bind settings =
    Config.classify_mail config
    |> Or_error.of_option
         ~error:
           (Error.of_string
              "classify-mail is not configured: set [classify_mail destinations]")
    |> Deferred.return
  and llm_settings =
    Config.llm_completions config
    |> Or_error.of_option
         ~error:
           (Error.of_string "LLM completions are not configured: set [llm_completions]")
    |> Deferred.return
  in
  let%map llm = Gk_tools_helpers.Llm_completions.create llm_settings in
  settings, llm
;;

let system_prompt (settings : Config.Classify_mail_settings.t) =
  let folders =
    Nonempty_list.map
      settings.destinations
      ~f:(fun ({ folder; description } : Config.Classify_mail_settings.Destination.t) ->
        [%string "%{folder#Mail_folder}: %{description}"])
    |> Nonempty_list.to_list
    |> String.concat ~sep:"\n"
  in
  let instructions =
    [%string
      {|Classify the email you are given. Reply with exactly one JSON object whose only keys are "target_folder" and "reason". Do not include prose or Markdown fences.
Set "target_folder" to one of these folder names as a string, or to JSON null if none fit:

%{folders}

Choose a folder only when its description matches the email. If none of these folders match, set "target_folder" to null so the email is not moved.

Set "reason" to a short, one-sentence explanation of the classification.|}]
    |> String.Utf8.sanitize
  in
  Option.value_map settings.system_prompt ~default:instructions ~f:(fun system_prompt ->
    String.Utf8.concat [ system_prompt; String.Utf8.of_string "\n\n"; instructions ])
;;

let classify ~llm ~(settings : Config.Classify_mail_settings.t) (message : _ Message.t) =
  let%bind { text; attachment_tool } = Deferred.return message.content in
  let tools = Option.map attachment_tool ~f:Nonempty_list.singleton in
  let%bind response =
    Gk_tools_helpers.Llm_completions.complete
      llm
      ?tools
      ~instructions:(system_prompt settings)
      [ { role = User; content = text } ]
  in
  Decision.of_response ~destinations:settings.destinations response |> Deferred.return
;;

let move_to ~root ~folder ~destination_folder (message : unit Message.t) =
  let%bind message_id =
    Or_error.of_option message.message_id ~error:(Error.of_string "no Message-ID")
    |> Deferred.return
  in
  let%bind files =
    Maildir.message_files ~dir:(File_path.Absolute.append root folder) message_id
  in
  let%bind files =
    Nonempty_list.of_list files
    |> Or_error.of_option_lazy_sexp
         ~error:
           [%lazy_message "no copy of the message in the folder" (message_id : string)]
    |> Deferred.return
  in
  Deferred.Or_error.List.iter
    (Nonempty_list.to_list files)
    ~how:`Sequential
    ~f:(Maildir.move ~destination_dir:(File_path.Absolute.append root destination_folder))
;;

let report ~completed ~total ({ subject; message_id; _ } : _ Message.t) result =
  match result with
  | Error error ->
    [%log.info
      ""
        (completed : int)
        (total : int)
        (subject : string option)
        (message_id : string option)
        (error : Error.t)]
  | Ok (decision : Decision.t) ->
    let classification = Classification.of_decision ~subject ~message_id decision in
    [%log.info "" (completed : int) (total : int) (classification : Classification.t)]
;;

let confirm_moves ~yes ~fallback folders =
  let to_fallback =
    Option.bind fallback ~f:(fun fallback ->
      let count = List.count folders ~f:(Mail_folder.equal fallback) in
      Option.some_if
        (count > 0)
        [%string ", %{count#Int} of them to the fallback %{fallback#Mail_folder}"])
    |> Option.value ~default:""
  in
  let count = List.length folders in
  Confirm.ask
    ~yes
    ~prompt:
      [%string "Move %{count#Int} message(s) to the proposed folders%{to_fallback}?"]
;;

module Options = struct
  type t =
    { folder : Mail_folder.t
    ; fallback : Mail_folder.t option
    ; max_concurrent_jobs : int
    ; dry_run : bool
    ; yes : bool
    ; pager : string
    }

  let param =
    let%map_open.Command folder =
      flag "folder" (required Mail_folder.arg_type) ~doc:"FOLDER source folder"
    and fallback =
      flag
        "fallback"
        (optional Mail_folder.arg_type)
        ~doc:"FOLDER move messages here if they match no folder or can't be classified"
    and max_concurrent_jobs =
      flag_optional_with_default_doc_sexp
        "jobs"
        int
        [%sexp_of: int]
        ~default:8
        ~doc:"N classify up to N emails at once"
    and dry_run =
      flag
        "dry-run"
        no_arg
        ~doc:" send mail to the model and review decisions without moving messages"
    and yes = Confirm.yes_param
    and pager =
      flag_optional_with_default_doc_string
        "pager"
        string
        Fn.id
        ~default:"less -R"
        ~doc:"COMMAND pager for reviewing classifications"
    in
    { folder; fallback; max_concurrent_jobs; dry_run; yes; pager }
  ;;
end

let destinations
  (settings : Config.Classify_mail_settings.t)
  ~fallback
  ~source
  ~of_folder
  ~equal
  =
  Nonempty_list.map settings.destinations ~f:(fun { folder; _ } -> folder)
  |> Nonempty_list.append _ (Option.to_list fallback)
  |> Nonempty_list.map ~f:(fun folder ->
    let%map.Or_error destination = of_folder folder in
    folder, destination)
  |> Nonempty_list.combine_or_errors
  |> Or_error.map
       ~f:
         (Nonempty_list.filter ~f:(fun (_, destination) -> not (equal destination source)))
;;

let review
  { Options.fallback; max_concurrent_jobs; dry_run; yes; pager; _ }
  ~llm
  ~settings
  ~destinations
  messages
  =
  let total = List.length messages in
  let completed = ref 0 in
  [%log.info "classifying mail" (dry_run : bool) ~messages:(total : int)];
  let%bind.Deferred results =
    Deferred.List.map
      messages
      ~how:(`Max_concurrent_jobs max_concurrent_jobs)
      ~f:(fun message ->
        let%map.Deferred result = classify ~llm ~settings message in
        Int.incr completed;
        report ~completed:!completed ~total message result;
        message, result)
  in
  let moves =
    List.filter_map results ~f:(fun (message, result) ->
      let%bind.Option folder =
        match (result : Decision.t Or_error.t) with
        | Ok { target = Folder folder; _ } -> Some folder
        | Ok { target = No_match; _ } | Error _ -> fallback
      in
      List.find destinations ~f:(fun (name, _) -> Mail_folder.equal name folder)
      |> Option.map ~f:(fun destination -> message, destination))
  in
  [%log.debug
    "planned moves"
      ~moves:
        (List.map moves ~f:(fun ((message : _ Message.t), (folder, _)) ->
           message.message_id, folder)
         : (string option * Mail_folder.t) list)];
  let%bind.Deferred () = Log.Global.flushed () in
  let%bind () =
    Deferred.Or_error.try_with ~extract_exn:true (fun () ->
      List.map results ~f:(fun ((message : _ Message.t), result) ->
        let classification =
          let%map.Or_error (decision : Decision.t) = result in
          Classification.of_decision
            ~subject:message.subject
            ~message_id:message.message_id
            decision
        in
        [%sexp (classification : Classification.t Or_error.t)])
      |> [%sexp_of: Sexp.t list]
      |> Sexp.to_string_hum
      |> Async_interactive.show_string_with_pager ~pager)
  in
  let%bind () =
    (match fallback, results with
     | Some _, _ | None, [] -> Ok ()
     | None, _ -> Or_error.find_map_ok results ~f:snd |> Or_error.ignore_m)
    |> Deferred.return
  in
  let%map approved =
    if dry_run || List.is_empty moves
    then return false
    else
      List.map moves ~f:(fun (_, (folder, _)) -> folder) |> confirm_moves ~yes ~fallback
  in
  Bool.select approved moves []
;;

let run_maildir (options : Options.t) ~files =
  Log.Global.set_output [ Log.Output.stderr ~format:`Sexp_hum () ];
  let%bind folder = Maildir.of_folder options.folder |> Deferred.return in
  let%bind root = Maildir.account_root ~folder ~files |> Deferred.return in
  let%bind settings, llm = configured_settings ()
  and input =
    Deferred.Or_error.try_with ~extract_exn:true (fun () ->
      let chunks, writer = Pipe.create () in
      (* [Reader.contents] closes stdin, which the pager needs to inherit. *)
      let%map.Deferred () =
        Monitor.protect
          (fun () -> Reader.transfer (force Reader.stdin) writer)
          ~finally:(fun () ->
            Pipe.close writer;
            Deferred.unit)
      and input = Pipe.to_list chunks in
      String.concat input)
  in
  let%bind destinations =
    destinations
      settings
      ~fallback:options.fallback
      ~source:folder
      ~of_folder:Maildir.of_folder
      ~equal:File_path.Relative.equal
    |> Deferred.return
  in
  let%bind moves =
    review options ~llm ~settings ~destinations (Message.list_of_pipe input)
  in
  let%map.Deferred move_results =
    Deferred.List.map
      moves
      ~how:`Sequential
      ~f:(fun (message, (name, destination_folder)) ->
        let%map.Deferred result = move_to ~root ~folder ~destination_folder message in
        Result.iter_error result ~f:(fun error ->
          [%log.info
            "move failed"
              ~subject:(message.subject : string option)
              ~destination_folder:(name : Mail_folder.t)
              (error : Error.t)]);
        result)
  in
  if not (List.is_empty moves)
  then
    [%log.info "moves completed" ~moved:(List.count move_results ~f:Result.is_ok : int)];
  Or_error.combine_errors_unit move_results
;;

let command =
  Command.async_or_error
    ~extract_exn:true
    ~summary:"Classify piped emails and confirm before moving them to configured folders"
    (let%map_open.Command options = Options.param
     and files =
       flag
         "file"
         (Nonempty_list.flag
            (Command.Arg_type.map
               File_path.arg_type
               ~f:Filesystem_core.make_absolute_under_cwd))
         ~doc:"FILE a file of the selected email (repeat for each of its files)"
     and () = Log.Global.set_level_via_param () in
     fun () -> run_maildir options ~files)
;;

let run_imap (options : Options.t) ~llm ~settings ~destinations ~limit imap =
  let%bind uids = Imap.newest imap ~limit in
  let%bind messages =
    Deferred.Or_error.List.map uids ~how:`Sequential ~f:(fun uid ->
      let%map raw = Imap.fetch imap uid in
      Message.of_imap ~uid raw)
  in
  let%bind moves = review options ~llm ~settings ~destinations messages in
  Deferred.Or_error.List.iter
    moves
    ~how:`Sequential
    ~f:(fun (message, (_, destination)) -> Imap.move imap message.source ~destination)
;;

let imap_command =
  let server_arg =
    Command.Arg_type.create (fun host ->
      if String.mem host ':'
      then Host_and_port.of_string host
      else Host_and_port.create ~host ~port:993)
  in
  Command.async_or_error
    ~extract_exn:true
    ~summary:"Classify recent IMAP messages and confirm before moving them on the server"
    (let%map_open.Command options = Options.param
     and server =
       flag
         "server"
         (required server_arg)
         ~doc:"HOST[:PORT] IMAP server (implicit TLS, default port 993)"
     and username = flag "username" (required string) ~doc:"USER authentication username"
     and password =
       Gk_tools_helpers.Secret_source.param
         ~prefix:"password"
         ~doc:"IMAP password"
         ~if_nothing_chosen:Raise
         ()
     and delimiter =
       flag_optional_with_default_doc_string
         "delimiter"
         char
         Char.to_string
         ~default:'.'
         ~doc:"CHAR IMAP folder separator"
     and limit =
       flag_optional_with_default_doc_sexp
         "limit"
         int
         [%sexp_of: int]
         ~default:10
         ~doc:"N newest undeleted messages by UID"
     and () = Log.Global.set_level_via_param () in
     fun () ->
       Log.Global.set_output [ Log.Output.stderr ~format:`Sexp_hum () ];
       let%bind settings, llm = configured_settings ()
       and password =
         Gk_tools_helpers.Secret_source.resolve password ~name:"IMAP password"
       in
       let of_folder = Imap.Mailbox.of_folder ~delimiter in
       let%bind mailbox = of_folder options.folder |> Deferred.return in
       let%bind destinations =
         destinations
           settings
           ~fallback:options.fallback
           ~source:mailbox
           ~of_folder
           ~equal:Imap.Mailbox.equal
         |> Deferred.return
       in
       Imap.with_mailbox
         ~server
         ~username
         ~password
         ~mailbox
         ~f:(run_imap options ~llm ~settings ~destinations ~limit))
;;
