(* Serves the static files in _build/default/examples on http://localhost:8080/ (set PORT and ROOT to change them). /01_simple/ serves 01_simple/index.html.
   POST /06_net/api is the server of 06_net *)

let content_type path =
  match Filename.extension path with
  | ".html" -> "text/html; charset=utf-8"
  | ".js" -> "text/javascript"
  | ".txt" -> "text/plain; charset=utf-8"
  | _ -> "application/octet-stream"

let route root request : Http.Status.t * Http.Header.t * string =
  let not_found =
    (`Not_found, Http.Header.of_list [ ("content-type", "text/plain") ], "not found")
  in
  (* Drop the query, such as ?fake, and pick the file by the path alone *)
  let resource = List.hd (String.split_on_char '?' (Http.Request.resource request)) in
  let segments = List.filter (( <> ) "") (String.split_on_char '/' resource) in
  (* Never serve anything outside root *)
  if Http.Request.meth request <> `GET || List.mem ".." segments then not_found
  else
    let path = String.concat "/" segments in
    let path =
      if path = "" || String.ends_with ~suffix:"/" resource then path ^ "/index.html" else path
    in
    match Eio.Path.load Eio.Path.(root / path) with
    | body -> (`OK, Http.Header.of_list [ ("content-type", content_type path) ], body)
    | exception Eio.Io _ -> not_found

let () =
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let root =
    Eio.Path.(
      Eio.Stdenv.fs env / Option.value ~default:"_build/default/examples" (Sys.getenv_opt "ROOT"))
  in
  let callback _socket request body =
    let status, headers, body =
      if Http.Request.meth request = `POST && Http.Request.resource request = "/06_net/api" then
        let { Uuu_net.status; body } = Guestbook_server.handle (Eio.Flow.read_all body) in
        ( Http.Status.of_int status,
          Http.Header.of_list
            [
              ( "content-type",
                if status = 200 then "application/json" else "application/problem+json" );
            ],
          body )
      else route root request
    in
    Cohttp_eio.Server.respond_string ~headers ~status ~body ()
  in
  let port = Option.fold ~none:8080 ~some:int_of_string (Sys.getenv_opt "PORT") in
  Eio.traceln "listening on http://localhost:%d/01_simple/" port;
  Cohttp_eio.Server.run
    (Eio.Net.listen env#net ~sw ~backlog:128 ~reuse_addr:true
       (`Tcp (Eio.Net.Ipaddr.V4.loopback, port)))
    (Cohttp_eio.Server.make ~callback ())
    ~on_error:(fun e -> Eio.traceln "server error: %a" Eio.Exn.pp e)
