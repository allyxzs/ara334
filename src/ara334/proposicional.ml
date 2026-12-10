(* proposicional.ml — lógica proposicional: parser, avaliação,
   tabela-verdade, NNF, CNF, DPLL e árvore sintática em SVG.
   ARA 334 — Lógica Matemática, por allyxzs. *)

type formula =
  | Var of string
  | Verdadeiro
  | Falso
  | Nao of formula
  | E of formula * formula
  | Ou of formula * formula
  | Imp of formula * formula
  | Iff of formula * formula

exception Erro_parse of string

(* ---------- Normalização de símbolos unicode para ASCII ---------- *)

let normaliza s =
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  let tenta u r =
    let lu = String.length u in
    if !i + lu <= n && String.sub s !i lu = u then
      (Buffer.add_string buf r; i := !i + lu; true)
    else false
  in
  while !i < n do
    if tenta "\xC2\xAC" "~" then ()           (* ¬ *)
    else if tenta "\xE2\x88\xA7" "&" then ()   (* ∧ *)
    else if tenta "\xE2\x88\xA8" "|" then ()   (* ∨ *)
    else if tenta "\xE2\x86\x92" "->" then ()  (* → *)
    else if tenta "\xE2\x86\x94" "<->" then () (* ↔ *)
    else if tenta "\xE2\x88\x80" "forall " then () (* ∀ *)
    else if tenta "\xE2\x88\x83" "exists " then () (* ∃ *)
    else if tenta "\xE2\x8A\xA5" "Falso" then ()   (* ⊥ *)
    else if tenta "\xE2\x8A\xA4" "Verdadeiro" then () (* ⊤ *)
    else (Buffer.add_char buf s.[!i]; incr i)
  done;
  Buffer.contents buf

(* ---------- Lexer ---------- *)

type token =
  | TVar of string
  | TNot | TAnd | TOr | TImp | TIff | TLP | TRP
  | TTrue | TFalse | TEOF

let lex s =
  let s = normaliza s in
  let n = String.length s in
  let i = ref 0 in
  let toks = ref [] in
  let eh_letra c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') in
  let eh_alnum c = eh_letra c || (c >= '0' && c <= '9') || c = '_' in
  while !i < n do
    let c = s.[!i] in
    if c = ' ' || c = '\t' || c = '\n' || c = '\r' then incr i
    else if c = '~' then (toks := TNot :: !toks; incr i)
    else if c = '&' then (toks := TAnd :: !toks; incr i)
    else if c = '|' then (toks := TOr :: !toks; incr i)
    else if c = '(' then (toks := TLP :: !toks; incr i)
    else if c = ')' then (toks := TRP :: !toks; incr i)
    else if c = '-' then
      if !i + 1 < n && s.[!i + 1] = '>' then
        (toks := TImp :: !toks; i := !i + 2)
      else raise (Erro_parse "esperava '->' após '-'")
    else if c = '<' then
      if !i + 2 < n && s.[!i + 1] = '-' && s.[!i + 2] = '>' then
        (toks := TIff :: !toks; i := !i + 3)
      else raise (Erro_parse "esperava '<->' após '<'")
    else if eh_letra c then
      let j = ref !i in
      while !j < n && eh_alnum s.[!j] do incr j done;
      let w = String.sub s !i (!j - !i) in
      i := !j;
      if w = "Falso" then toks := TFalse :: !toks
      else if w = "Verdadeiro" then toks := TTrue :: !toks
      else toks := TVar w :: !toks
    else raise (Erro_parse ("caractere inesperado: " ^ String.make 1 c))
  done;
  List.rev (TEOF :: !toks)

(* ---------- Parser (precedência: ¬ > ∧ > ∨ > → > ↔) ---------- *)

let parse s =
  let toks = ref (lex s) in
  let peek () = match !toks with [] -> TEOF | t :: _ -> t in
  let consome () = match !toks with [] -> () | _ :: r -> toks := r in
  let rec parse_iff () =
    let a = parse_imp () in
    if peek () = TIff then (consome (); Iff (a, parse_iff ())) else a
  and parse_imp () =
    let a = parse_or () in
    if peek () = TImp then (consome (); Imp (a, parse_imp ())) else a
  and parse_or () =
    let rec loop a =
      if peek () = TOr then (consome (); loop (Ou (a, parse_and ()))) else a
    in
    loop (parse_and ())
  and parse_and () =
    let rec loop a =
      if peek () = TAnd then (consome (); loop (E (a, parse_un ()))) else a
    in
    loop (parse_un ())
  and parse_un () =
    if peek () = TNot then (consome (); Nao (parse_un ())) else parse_atom ()
  and parse_atom () =
    match peek () with
    | TVar v -> consome (); Var v
    | TTrue -> consome (); Verdadeiro
    | TFalse -> consome (); Falso
    | TLP ->
        consome ();
        let f = parse_iff () in
        (match peek () with
         | TRP -> consome ()
         | _ -> raise (Erro_parse "esperava ')'"));
        f
    | _ -> raise (Erro_parse "esperava uma fórmula")
  in
  let f = parse_iff () in
  if peek () <> TEOF then raise (Erro_parse "texto após o fim da fórmula");
  f

(* ---------- Impressão (com parênteses mínimos) ---------- *)

let prec = function
  | Iff _ -> 1 | Imp _ -> 2 | Ou _ -> 3 | E _ -> 4 | Nao _ -> 5 | _ -> 6

let rec mostra_prec ctx f =
  let p = prec f in
  let s =
    match f with
    | Var v -> v
    | Verdadeiro -> "Verdadeiro"
    | Falso -> "Falso"
    | Nao a -> "¬" ^ mostra_prec 5 a
    | E (a, b) -> mostra_prec 4 a ^ " ∧ " ^ mostra_prec 5 b
    | Ou (a, b) -> mostra_prec 3 a ^ " ∨ " ^ mostra_prec 4 b
    | Imp (a, b) -> mostra_prec 3 a ^ " → " ^ mostra_prec 2 b
    | Iff (a, b) -> mostra_prec 2 a ^ " ↔ " ^ mostra_prec 1 b
  in
  if p < ctx then "(" ^ s ^ ")" else s

let mostra f = mostra_prec 0 f

(* ---------- Avaliação e tabela-verdade ---------- *)

let rec variaveis f =
  let rec colhe acc = function
    | Var v -> if List.mem v acc then acc else v :: acc
    | Verdadeiro | Falso -> acc
    | Nao a -> colhe acc a
    | E (a, b) | Ou (a, b) | Imp (a, b) | Iff (a, b) ->
        colhe (colhe acc a) b
  in
  List.sort String.compare (colhe [] f)

let rec avalia f valoracao =
  match f with
  | Var v -> List.assoc v valoracao
  | Verdadeiro -> true
  | Falso -> false
  | Nao a -> not (avalia a valoracao)
  | E (a, b) -> avalia a valoracao && avalia b valoracao
  | Ou (a, b) -> avalia a valoracao || avalia b valoracao
  | Imp (a, b) -> (not (avalia a valoracao)) || avalia b valoracao
  | Iff (a, b) -> avalia a valoracao = avalia b valoracao

let tabela f =
  let vs = variaveis f in
  let rec todas = function
    | [] -> [ [] ]
    | v :: r ->
        let resto = todas r in
        List.map (fun valora -> (v, true) :: valora) resto
        @ List.map (fun valora -> (v, false) :: valora) resto
  in
  List.map (fun valora -> (valora, avalia f valora)) (todas vs)

type classificacao = Tautologia | Contradicao | Contingente

let classifica f =
  let tab = tabela f in
  let todos_v = List.for_all snd tab in
  let todos_f = List.for_all (fun (_, r) -> not r) tab in
  if todos_v then Tautologia
  else if todos_f then Contradicao
  else Contingente

let satisfativel f = classifica f <> Contradicao

let texto_classificacao = function
  | Tautologia -> "tautologia"
  | Contradicao -> "contradição"
  | Contingente -> "contingente"

(* ---------- NNF e CNF ---------- *)

let rec nnf = function
  | Var v -> Var v
  | Verdadeiro -> Verdadeiro
  | Falso -> Falso
  | Nao f -> (
      match f with
      | Var v -> Nao (Var v)
      | Verdadeiro -> Falso
      | Falso -> Verdadeiro
      | Nao a -> nnf a
      | E (a, b) -> Ou (nnf (Nao a), nnf (Nao b))
      | Ou (a, b) -> E (nnf (Nao a), nnf (Nao b))
      | Imp (a, b) -> E (nnf a, nnf (Nao b))
      | Iff (a, b) -> Ou (E (nnf a, nnf (Nao b)), E (nnf (Nao a), nnf b)))
  | E (a, b) -> E (nnf a, nnf b)
  | Ou (a, b) -> Ou (nnf a, nnf b)
  | Imp (a, b) -> Ou (nnf (Nao a), nnf b)
  | Iff (a, b) -> E (Ou (nnf (Nao a), nnf b), Ou (nnf a, nnf (Nao b)))

(* Um literal é (variável, positiva?). Uma cláusula é uma lista de
   literais; uma CNF é uma lista de cláusulas. [] = verdadeiro,
   [[]] = falso. *)
type literal = string * bool
type clausula = literal list
type cnf = clausula list

let rec cnf_of f =
  match nnf f with
  | Var v -> [ [ (v, true) ] ]
  | Verdadeiro -> []
  | Falso -> [ [] ]
  | Nao (Var v) -> [ [ (v, false) ] ]
  | E (a, b) -> cnf_of a @ cnf_of b
  | Ou (a, b) ->
      let ca = cnf_of a and cb = cnf_of b in
      List.concat
        (List.map (fun cla -> List.map (fun clb -> cla @ clb) cb) ca)
  | _ -> failwith "cnf_of: NNF incompleta"

let mostra_literal (v, positiva) = if positiva then v else "¬" ^ v

let mostra_clausula cl =
  "(" ^ String.concat " ∨ " (List.map mostra_literal cl) ^ ")"

let mostra_cnf c =
  match c with
  | [] -> "Verdadeiro"
  | [ [] ] -> "Falso"
  | _ -> String.concat " ∧ " (List.map mostra_clausula c)

(* ---------- DPLL ---------- *)

type dpll_resultado = Sat of (string * bool) list | Unsat

(* Simplifica as cláusulas com a atribuição (v, b): remove cláusulas
   satisfeitas e literais falsos das restantes. *)
let simplifica cs (v, b) =
  List.filter_map
    (fun cl ->
      if List.mem (v, b) cl then None
      else
        let cl' =
          List.filter (fun (w, p) -> not (w = v && p <> b)) cl
        in
        Some cl')
    cs

let unitaria cs =
  let rec busca = function
    | [] -> None
    | [ lit ] :: _ -> Some lit
    | _ :: resto -> busca resto
  in
  busca cs

let literal_puro cs =
  let todos = List.concat cs in
  let rec busca = function
    | [] -> None
    | (v, p) :: resto ->
        if List.exists (fun (w, q) -> w = v && q <> p) todos then
          busca resto
        else Some (v, p)
  in
  busca todos

let rec dpll cs modelo =
  if List.exists (fun cl -> cl = []) cs then Unsat
  else if cs = [] then Sat (List.sort compare modelo)
  else
    match unitaria cs with
    | Some lit -> dpll (simplifica cs lit) (lit :: modelo)
    | None -> (
        match literal_puro cs with
        | Some lit -> dpll (simplifica cs lit) (lit :: modelo)
        | None ->
            let (v, _) = List.hd (List.hd cs) in
            (match dpll (simplifica cs (v, true)) ((v, true) :: modelo) with
             | Sat _ as s -> s
             | Unsat -> dpll (simplifica cs (v, false)) ((v, false) :: modelo)))

let sat f = dpll (cnf_of f) []

let mostra_modelo modelo =
  String.concat ", "
    (List.map
       (fun (v, b) -> v ^ " = " ^ if b then "V" else "F")
       modelo)

(* ---------- Árvore sintática em SVG ---------- *)

let svg_arvore f =
  let nos = ref [] in
  let arestas = ref [] in
  let prox = ref 0.0 in
  let rec layout f prof =
    match f with
    | Var _ | Verdadeiro | Falso ->
        let x = !prox in
        prox := !prox +. 1.0;
        let rot =
          match f with
          | Var v -> v
          | Verdadeiro -> "⊤"
          | Falso -> "⊥"
          | _ -> "?"
        in
        nos := (x, prof, rot) :: !nos;
        (x, prof)
    | Nao a ->
        let (cx, cy) = layout a (prof + 1) in
        nos := (cx, prof, "¬") :: !nos;
        arestas := ((cx, prof), (cx, cy)) :: !arestas;
        (cx, prof)
    | E (a, b) | Ou (a, b) | Imp (a, b) | Iff (a, b) ->
        let (lx, ly) = layout a (prof + 1) in
        let (rx, ry) = layout b (prof + 1) in
        let x = (lx +. rx) /. 2.0 in
        let rot =
          match f with
          | E _ -> "∧"
          | Ou _ -> "∨"
          | Imp _ -> "→"
          | Iff _ -> "↔"
          | _ -> "?"
        in
        nos := (x, prof, rot) :: !nos;
        arestas := ((x, prof), (lx, ly)) :: !arestas;
        arestas := ((x, prof), (rx, ry)) :: !arestas;
        (x, prof)
  in
  let _ = layout f 0 in
  let max_x = !prox -. 1.0 in
  let max_prof = List.fold_left (fun m (_, p, _) -> max m p) 0 !nos in
  let largura = int_of_float (max_x *. 70.0) + 120 in
  let altura = (max_prof + 1) * 70 + 70 in
  let px x = 60.0 +. x *. 70.0 in
  let py p = 50.0 +. float_of_int p *. 70.0 in
  let buf = Buffer.create 2048 in
  let add s = Buffer.add_string buf s in
  add
    (Printf.sprintf
       "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" \
        viewBox=\"0 0 %d %d\">\n"
       largura altura largura altura);
  add
    (Printf.sprintf
       "<rect x=\"0\" y=\"0\" width=\"%d\" height=\"%d\" fill=\"#ffffff\"/>\n"
       largura altura);
  add
    (Printf.sprintf
       "<text x=\"%d\" y=\"24\" text-anchor=\"middle\" font-family=\"sans-serif\" \
        font-size=\"16\" font-weight=\"bold\" fill=\"#1a5276\">Árvore sintática — \
        %s</text>\n"
       (largura / 2) (mostra f));
  List.iter
    (fun ((x1, p1), (x2, p2)) ->
      add
        (Printf.sprintf
           "<line x1=\"%.1f\" y1=\"%.1f\" x2=\"%.1f\" y2=\"%.1f\" stroke=\"#1a5276\" \
            stroke-width=\"2\"/>\n"
           (px x1) (py p1 +. 16.0) (px x2) (py p2 -. 16.0)))
    !arestas;
  List.iter
    (fun (x, p, rot) ->
      add
        (Printf.sprintf
           "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"16\" fill=\"#d6eaf8\" \
            stroke=\"#1a5276\" stroke-width=\"2\"/>\n"
           (px x) (py p));
      add
        (Printf.sprintf
           "<text x=\"%.1f\" y=\"%.1f\" text-anchor=\"middle\" \
            font-family=\"sans-serif\" font-size=\"14\" font-weight=\"bold\" \
            fill=\"#1a5276\">%s</text>\n"
           (px x) (py p +. 5.0) rot))
    !nos;
  add "</svg>\n";
  Buffer.contents buf
