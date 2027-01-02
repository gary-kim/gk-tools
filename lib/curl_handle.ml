open! Core
open! Async

let with_handle f =
  Deferred.Or_error.try_with_join ~extract_exn:true (fun () ->
    force Curl_async.global_init;
    let curl = Curl.init () in
    Monitor.protect
      ~finally:(fun () ->
        Curl.cleanup curl;
        Deferred.unit)
      (fun () ->
        Curl.set_nosignal curl true;
        Curl.set_proxy curl "";
        f curl))
;;
