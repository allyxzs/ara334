(* json.ml — codificador JSON mínimo (sem dependências externas).
   ARA 334 — Lógica Matemática, por allyxzs. *)

type json =
  | JNull
  | JBool of bool
  | JInt of int
  | JFloat of float
  | JString of string
  | JList of json list
  | JObj of (string * json) list

let escapa s =
  let buf = Buffer.create (String.length s) in
  String.iter
    (function
      | '"' -> Buffer.add_string buf "\\\""
      | '\\' -> Buffer.add_string buf "\\\\"
      | '\n' -> Buffer.add_string buf "\\n"
      | '\r' -> Buffer.add_string buf "\\r"
      | '\t' -> Buffer.add_string buf "\\t"
      | c -> Buffer.add_char buf c)
    s;
  Buffer.contents buf

let rec codifica = function
  | JNull -> "null"
  | JBool true -> "true"
  | JBool false -> "false"
  | JInt n -> string_of_int n
  | JFloat x -> Printf.sprintf "%.6f" x
  | JString s -> "\"" ^ escapa s ^ "\""
  | JList l -> "[" ^ String.concat "," (List.map codifica l) ^ "]"
  | JObj pares ->
      "{"
      ^ String.concat ","
          (List.map
             (fun (k, v) -> "\"" ^ escapa k ^ "\":" ^ codifica v)
             pares)
      ^ "}"

let objeto pares = JObj pares
let lista l = JList l
let texto s = JString s
let inteiro n = JInt n
let booleano b = JBool b
let nulo = JNull
