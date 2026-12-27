(* Functions that build attributes (same shape as htmlit). *)
open Node

type t = attr
type 'a cons = 'a -> t

let v name value = Attr (name, value)
let void = v "" ""
let int name value = v name (string_of_int value)
let true' name = v name ""
let if' cond at = if cond then at else void
let if_some = function Some at -> at | None -> void

(* Common attributes (same as htmlit). *)
let accesskey value = v "accesskey" value
let action value = v "action" value
let alt value = v "alt" value
let autocomplete value = v "autocomplete" value
let autofocus = true' "autofocus"
let charset value = v "charset" value
let checked = true' "checked"
let class' value = v "class" value
let cols value = int "cols" value
let colspan value = int "colspan" value
let content value = v "content" value
let contenteditable value = v "contenteditable" (string_of_bool value)
let datetime value = v "datetime" value
let defer = true' "defer"
let dir value = v "dir" value
let disabled = true' "disabled"
let download value = v "download" value
let draggable value = v "draggable" (string_of_bool value)
let for' value = v "for" value
let height value = int "height" value
let hidden = true' "hidden"
let href value = v "href" value
let id value = v "id" value
let lang value = v "lang" value
let list value = v "list" value
let media value = v "media" value
let method' value = v "method" value
let name value = v "name" value
let placeholder value = v "placeholder" value
let popover value = v "popover" value
let popovertarget value = v "popovertarget" value
let popovertargetaction value = v "popovertargetaction" value
let rel value = v "rel" value
let required = true' "required"
let role value = v "role" value
let rows value = int "rows" value
let rowspan value = int "rowspan" value
let selected = true' "selected"
let spellcheck value = v "spellcheck" value
let src value = v "src" value
let style value = v "style" value
let tabindex value = int "tabindex" value
let title value = v "title" value
let type' value = v "type" value
let value value = v "value" value
let width value = int "width" value
let wrap value = v "wrap" value

(* Event handling. The event is passed with Brr's event type (Ev.click etc.). f ev is called while the event is dispatching (call Ev.prevent_default etc. here),
   and the action it returns runs later. capture, once and passive are addEventListener options (same as Brr's Ev.listen_opts). *)
let on ?(capture = false) ?(once = false) ?(passive = false) type' f =
  On
    {
      name = Jstr.to_string (Brr.Ev.Type.name type');
      capture;
      once;
      passive;
      handle = (fun _ ev -> f (Jv.Id.of_jv ev));
    }

(* Passes the drawn element once it is in the DOM (React's ref). The returned function is called when the element is removed or the ref changes. *)
let ref f = Ref f
