(* Functions that build the view tree (same shape as htmlit). *)
open Atom
open Node

type html = node
type cons = ?at:At.t list -> html list -> html
type void_cons = ?at:At.t list -> unit -> html

let v ?(at = []) tag children = Element { tag; at; children }
let txt text = Text text
let txt_of f value = txt (f value)
let txtf format = Printf.ksprintf txt format
let sp = txt " "
let nbsp = txt "\u{00A0}"

let splice ?sep children =
  match sep with
  | None -> Splice children
  | Some sep ->
      Splice
        (List.concat
           (List.mapi (fun i child -> if i = 0 then [ child ] else [ sep; child ]) children))

let unsafe_raw raw = Raw raw
let void = Splice []

(* Adds a view transition to elements (React's ViewTransition). It also applies to elements under key and splice; for regions such as suspense, it applies to the elements of the content and the fallback. *)
let view_transition ?name ?default ?enter ?exit ?share ?update ?on_enter ?on_exit ?on_share
    ?on_update node =
  let transition =
    Transition { name; default; enter; exit; share; update; on_enter; on_exit; on_share; on_update }
  in
  let rec add = function
    | Element element -> Element { element with at = element.at @ [ transition ] }
    | Keyed (key, node) -> Keyed (key, add node)
    | Splice nodes -> Splice (List.map add nodes)
    | Region region ->
        Region
          {
            region with
            render = (fun () -> add (region.render ()));
            fallback = add region.fallback;
          }
    | node -> node
  in
  add node

(* Elements (same as htmlit). *)
let a ?at children = v ?at "a" children
let abbr ?at children = v ?at "abbr" children
let address ?at children = v ?at "address" children
let area ?at () = v ?at "area" []
let article ?at children = v ?at "article" children
let aside ?at children = v ?at "aside" children
let audio ?at children = v ?at "audio" children
let b ?at children = v ?at "b" children
let bdi ?at children = v ?at "bdi" children
let bdo ?at children = v ?at "bdo" children
let blockquote ?at children = v ?at "blockquote" children
let br ?at () = v ?at "br" []
let button ?at children = v ?at "button" children
let canvas ?at children = v ?at "canvas" children
let caption ?at children = v ?at "caption" children
let cite ?at children = v ?at "cite" children
let code ?at children = v ?at "code" children
let col ?at () = v ?at "col" []
let colgroup ?at children = v ?at "colgroup" children
let datalist ?at children = v ?at "datalist" children
let dd ?at children = v ?at "dd" children
let del ?at children = v ?at "del" children
let details ?at children = v ?at "details" children
let dfn ?at children = v ?at "dfn" children
let div ?at children = v ?at "div" children
let dl ?at children = v ?at "dl" children
let dt ?at children = v ?at "dt" children
let em ?at children = v ?at "em" children
let embed ?at () = v ?at "embed" []
let fieldset ?at children = v ?at "fieldset" children
let figcaption ?at children = v ?at "figcaption" children
let figure ?at children = v ?at "figure" children
let footer ?at children = v ?at "footer" children
let form ?at children = v ?at "form" children
let h1 ?at children = v ?at "h1" children
let h2 ?at children = v ?at "h2" children
let h3 ?at children = v ?at "h3" children
let h4 ?at children = v ?at "h4" children
let h5 ?at children = v ?at "h5" children
let h6 ?at children = v ?at "h6" children
let header ?at children = v ?at "header" children
let hgroup ?at children = v ?at "hgroup" children
let hr ?at () = v ?at "hr" []
let i ?at children = v ?at "i" children
let iframe ?at children = v ?at "iframe" children
let img ?at () = v ?at "img" []
let input ?at () = v ?at "input" []
let ins ?at children = v ?at "ins" children
let kbd ?at children = v ?at "kbd" children
let label ?at children = v ?at "label" children
let legend ?at children = v ?at "legend" children
let li ?at children = v ?at "li" children
let link ?at () = v ?at "link" []
let main ?at children = v ?at "main" children
let map ?at children = v ?at "map" children
let mark ?at children = v ?at "mark" children
let menu ?at children = v ?at "menu" children
let meta ?at () = v ?at "meta" []
let meter ?at children = v ?at "meter" children
let nav ?at children = v ?at "nav" children
let noscript ?at children = v ?at "noscript" children
let object' ?at children = v ?at "object" children
let ol ?at children = v ?at "ol" children
let optgroup ?at children = v ?at "optgroup" children
let option ?at children = v ?at "option" children
let output ?at children = v ?at "output" children
let p ?at children = v ?at "p" children
let pre ?at children = v ?at "pre" children
let progress ?at children = v ?at "progress" children
let q ?at children = v ?at "q" children
let rp ?at children = v ?at "rp" children
let rt ?at children = v ?at "rt" children
let ruby ?at children = v ?at "ruby" children
let s ?at children = v ?at "s" children
let samp ?at children = v ?at "samp" children
let script ?at children = v ?at "script" children
let section ?at children = v ?at "section" children
let select ?at children = v ?at "select" children
let small ?at children = v ?at "small" children
let source ?at () = v ?at "source" []
let span ?at children = v ?at "span" children
let strong ?at children = v ?at "strong" children
let style ?at children = v ?at "style" children
let sub ?at children = v ?at "sub" children
let summary ?at children = v ?at "summary" children
let sup ?at children = v ?at "sup" children
let table ?at children = v ?at "table" children
let tbody ?at children = v ?at "tbody" children
let td ?at children = v ?at "td" children
let textarea ?at children = v ?at "textarea" children
let tfoot ?at children = v ?at "tfoot" children
let th ?at children = v ?at "th" children
let thead ?at children = v ?at "thead" children
let time ?at children = v ?at "time" children
let title ?at children = v ?at "title" children
let tr ?at children = v ?at "tr" children
let track ?at () = v ?at "track" []
let u ?at children = v ?at "u" children
let ul ?at children = v ?at "ul" children
let var ?at children = v ?at "var" children
let video ?at children = v ?at "video" children
let wbr ?at () = v ?at "wbr" []

let suspense ~fallback ~error render =
  Region { fallback; error; boundary = true; render; memo = None }

(* Loads a view function the first time it is drawn (React's lazy). The loader is a read atom, so the app's handler applies, and suspense waits while it loads.
   The store remembers the loaded view function. *)
let lazy' load =
  let view_atom = read_atom load in
  fun props -> (get_atom view_atom) props

(* Attaches a key that pairs the node with the previous draw. On list items, reordering does not recreate them. *)
let key key node = Keyed (key, node)

(* Rows keyed by their position (row i gets the key i), as Uuu.v's kept assumes *)
let indexed render items = List.mapi (fun i item -> key (string_of_int i) (render i item)) items

(* If render is the same as before (==) and arg is equal (equal, default shallow_equal like React.memo), it is not rerun when an outer region redraws. When an atom read with get inside changes, only this part redraws. *)
let memo ?(equal = shallow_equal) render arg =
  let error e =
    Brr.Console.error [ Jstr.v ("exception while drawing: " ^ message_of e) ];
    void
  in
  Region
    {
      fallback = void;
      error;
      boundary = false;
      render = (fun () -> render arg);
      (* If render is the same, arg has the same type, so passing it to equal is safe. *)
      memo =
        Some
          ( Obj.repr render,
            Obj.repr arg,
            fun old_arg new_arg -> equal (Obj.obj old_arg) (Obj.obj new_arg) );
    }
