(* primeira_ordem.ml — lógica de primeira ordem: termos, predicados,
   quantificadores, unificação de Robinson e resolução.
   ARA 334 — Lógica Matemática, por allyxzs.

   Convenção de nomes nos termos (documentada no README):
   - variáveis: letras de t a z, com dígitos opcionais (x, y, z, x1, ...);
   - constantes: qualquer outro identificador sem parênteses (a, b, Joao);
   - funções: identificadores seguidos de parênteses (f(x), g(a, b)). *)

type termo =
  | Variavel of string
  | Constante of string
  | Funcao of string * termo list

type fol =
  | Atom of string * termo list
  | Top
  | Bot
  | Nao of fol
  | E of fol * fol
  | Ou of fol * fol
  | Imp of fol * fol
  | Iff of fol * fol
  | ParaTodo of string * fol
  | Existe of string * fol

exception Erro_parse of string
exception Falha_unificacao

(* ---------- Termos ---------- *)

let eh_variavel nome =
  let n = String.length nome in
  n >= 1 && nome.[0] >= 't' && nome.[0] <= 'z'
  &&
  let rec ok i =
    i >= n || ((nome.[i] >= '0' && nome.[i] <= '9') && ok (i + 1))
  in
  ok 1

let rec mostra_termo = function
  | Variavel v -> v
  | Constante c -> c
  | Funcao (f, args) ->
      f ^ "(" ^ String.concat ", " (List.map mostra_termo args) ^ ")"

(* ---------- Lexer de termos e fórmulas ---------- *)

type token =
  | TIdent of string
  | TNot | TAnd | TOr | TImp | TIff | TLP | TRP | TComma | TDot
  | TForall | TExists | TTrue | TFalse | TEOF

let lex s =
  let s = Proposicional.normaliza s in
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
    else if c = ',' then (toks := TComma :: !toks; incr i)
    else if c = '.' then (toks := TDot :: !toks; incr i)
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
      if w = "forall" then toks := TForall :: !toks
      else if w = "exists" then toks := TExists :: !toks
      else if w = "Falso" then toks := TFalse :: !toks
      else if w = "Verdadeiro" then toks := TTrue :: !toks
      else toks := TIdent w :: !toks
    else raise (Erro_parse ("caractere inesperado: " ^ String.make 1 c))
  done;
  List.rev (TEOF :: !toks)

(* ---------- Parser ---------- *)

let parse_termo s =
  let toks = ref (lex s) in
  let peek () = match !toks with [] -> TEOF | t :: _ -> t in
  let consome () = match !toks with [] -> () | _ :: r -> toks := r in
  let rec parse_t () =
    match peek () with
    | TIdent nome ->
        consome ();
        if peek () = TLP then (
          consome ();
          let args = parse_lista_args () in
          Funcao (nome, args))
        else if eh_variavel nome then Variavel nome
        else Constante nome
    | _ -> raise (Erro_parse "esperava um termo")
  and parse_lista_args () =
    match peek () with
    | TRP -> consome (); []
    | _ ->
        let primeiro = parse_t () in
        let rec resto acc =
          match peek () with
          | TComma -> consome (); resto (parse_t () :: acc)
          | TRP -> consome (); List.rev acc
          | _ -> raise (Erro_parse "esperava ',' ou ')' na lista de argumentos")
        in
        resto [ primeiro ]
  in
  let t = parse_t () in
  if peek () <> TEOF then raise (Erro_parse "texto após o fim do termo");
  t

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
    match peek () with
    | TNot -> consome (); Nao (parse_un ())
    | TForall ->
        consome ();
        let v =
          match peek () with
          | TIdent nome -> consome (); nome
          | _ -> raise (Erro_parse "esperava uma variável após 'forall'")
        in
        (match peek () with
         | TDot -> consome ()
         | _ -> raise (Erro_parse "esperava '.' após a variável quantificada"));
        ParaTodo (v, parse_iff ())
    | TExists ->
        consome ();
        let v =
          match peek () with
          | TIdent nome -> consome (); nome
          | _ -> raise (Erro_parse "esperava uma variável após 'exists'")
        in
        (match peek () with
         | TDot -> consome ()
         | _ -> raise (Erro_parse "esperava '.' após a variável quantificada"));
        Existe (v, parse_iff ())
    | _ -> parse_atom ()
  and parse_atom () =
    match peek () with
    | TIdent nome ->
        consome ();
        if peek () = TLP then (
          consome ();
          let args = parse_lista_args () in
          Atom (nome, args))
        else Atom (nome, [])
    | TTrue -> consome (); Top
    | TFalse -> consome (); Bot
    | TLP ->
        consome ();
        let f = parse_iff () in
        (match peek () with
         | TRP -> consome ()
         | _ -> raise (Erro_parse "esperava ')'"));
        f
    | _ -> raise (Erro_parse "esperava uma fórmula")
  and parse_lista_args () =
    match peek () with
    | TRP -> consome (); []
    | _ ->
        let primeiro = parse_t () in
        let rec resto acc =
          match peek () with
          | TComma -> consome (); resto (parse_t () :: acc)
          | TRP -> consome (); List.rev acc
          | _ -> raise (Erro_parse "esperava ',' ou ')' na lista de argumentos")
        in
        resto [ primeiro ]
  and parse_t () =
    match peek () with
    | TIdent nome ->
        consome ();
        if peek () = TLP then (
          consome ();
          let args = parse_lista_args () in
          Funcao (nome, args))
        else if eh_variavel nome then Variavel nome
        else Constante nome
    | _ -> raise (Erro_parse "esperava um termo")
  in
  let f = parse_iff () in
  if peek () <> TEOF then raise (Erro_parse "texto após o fim da fórmula");
  f

(* ---------- Impressão ---------- *)

let prec = function
  | Iff _ -> 1 | Imp _ -> 2 | Ou _ -> 3 | E _ -> 4 | Nao _ -> 5
  | ParaTodo _ | Existe _ -> 5
  | _ -> 6

let rec mostra_prec ctx f =
  let p = prec f in
  let s =
    match f with
    | Atom (nome, []) -> nome
    | Atom (nome, args) ->
        nome ^ "(" ^ String.concat ", " (List.map mostra_termo args) ^ ")"
    | Top -> "Verdadeiro"
    | Bot -> "Falso"
    | Nao a -> "¬" ^ mostra_prec 5 a
    | E (a, b) -> mostra_prec 4 a ^ " ∧ " ^ mostra_prec 5 b
    | Ou (a, b) -> mostra_prec 3 a ^ " ∨ " ^ mostra_prec 4 b
    | Imp (a, b) -> mostra_prec 3 a ^ " → " ^ mostra_prec 2 b
    | Iff (a, b) -> mostra_prec 2 a ^ " ↔ " ^ mostra_prec 1 b
    | ParaTodo (v, a) -> "∀" ^ v ^ ". " ^ mostra_prec 5 a
    | Existe (v, a) -> "∃" ^ v ^ ". " ^ mostra_prec 5 a
  in
  if p < ctx then "(" ^ s ^ ")" else s

let mostra f = mostra_prec 0 f

(* ---------- Substituição e unificação ---------- *)

type subst = (string * termo) list

let rec ocorre v = function
  | Variavel w -> v = w
  | Constante _ -> false
  | Funcao (_, args) -> List.exists (ocorre v) args

let rec aplica_subst s t =
  match t with
  | Variavel v -> (
      match (try Some (List.assoc v s) with Not_found -> None) with
      | None -> t
      | Some t' -> aplica_subst (List.remove_assoc v s) t')
  | Constante _ -> t
  | Funcao (f, args) -> Funcao (f, List.map (aplica_subst s) args)

let rec unifica_pares pares s =
  match pares with
  | [] -> s
  | (t1, t2) :: resto ->
      let t1 = aplica_subst s t1 and t2 = aplica_subst s t2 in
      if t1 = t2 then unifica_pares resto s
      else
        match (t1, t2) with
        | Variavel v, t | t, Variavel v ->
            if ocorre v t then raise Falha_unificacao
            else unifica_pares resto ((v, t) :: s)
        | Funcao (f, a1), Funcao (g, a2)
          when f = g && List.length a1 = List.length a2 ->
            unifica_pares (List.combine a1 a2 @ resto) s
        | _ -> raise Falha_unificacao

let normaliza_subst s =
  List.sort compare
    (List.map (fun (v, t) -> (v, aplica_subst s t)) s)

let unifica t1 t2 =
  try Some (normaliza_subst (unifica_pares [ (t1, t2) ] []))
  with Falha_unificacao -> None

let mostra_subst s =
  "{"
  ^ String.concat ", "
      (List.map (fun (v, t) -> v ^ " ↦ " ^ mostra_termo t) s)
  ^ "}"

(* ---------- Resolução ---------- *)

(* Um literal é (positiva?, predicado, argumentos). *)
type literal_fol = bool * string * termo list
type clausula_fol = literal_fol list

let mostra_literal (pos, p, args) =
  (if pos then "" else "¬")
  ^ p
  ^ (if args = [] then ""
     else "(" ^ String.concat ", " (List.map mostra_termo args) ^ ")")

let mostra_clausula cl =
  "{" ^ String.concat ", " (List.map mostra_literal cl) ^ "}"

let dedup_clausula cl =
  let rec aux vistos = function
    | [] -> List.rev vistos
    | l :: resto ->
        if List.mem l vistos then aux vistos resto
        else aux (l :: vistos) resto
  in
  aux [] cl

let aplica_subst_literal s (pos, p, args) =
  (pos, p, List.map (aplica_subst s) args)

(* Fatoração: unifica dois literais de mesmo sinal e predicado na
   cláusula; devolve as cláusulas fatoradas possíveis. *)
let fatora cl =
  let res = ref [] in
  let n = List.length cl in
  for i = 0 to n - 1 do
    for j = i + 1 to n - 1 do
      let (s1, p1, a1) = List.nth cl i in
      let (s2, p2, a2) = List.nth cl j in
      if s1 = s2 && p1 = p2 && List.length a1 = List.length a2 then
        try
          let s = unifica_pares (List.combine a1 a2) [] in
          let cl' =
            dedup_clausula (List.map (aplica_subst_literal s) cl)
          in
          if cl' <> cl then res := cl' :: !res
        with Falha_unificacao -> ()
    done
  done;
  !res

(* Resolve duas cláusulas: todos os resolventes possíveis. *)
let resolve_clausulas c1 c2 =
  let res = ref [] in
  List.iter
    (fun ((s1, p1, a1) as l1) ->
      List.iter
        (fun ((s2, p2, a2) as l2) ->
          if s1 <> s2 && p1 = p2 && List.length a1 = List.length a2 then
            try
              let s = unifica_pares (List.combine a1 a2) [] in
              let resto =
                List.filter (fun l -> l <> l1) c1
                @ List.filter (fun l -> l <> l2) c2
              in
              let resolv =
                dedup_clausula (List.map (aplica_subst_literal s) resto)
              in
              res := resolv :: !res
            with Falha_unificacao -> ())
        c2)
    c1;
  !res

type resultado_resolucao =
  | Refutado of int (* nº de cláusulas geradas até a refutação *)
  | Nao_refutado of int (* nº total de cláusulas ao saturar *)

let resolucao clausulas_iniciais =
  let max_rodadas = 200 in
  let base = ref (List.map dedup_clausula clausulas_iniciais) in
  let geradas = ref (List.length !base) in
  let rec rodada n =
    if List.mem [] !base then Refutado !geradas
    else if n >= max_rodadas then Nao_refutado (List.length !base)
    else
      let novas = ref [] in
      let arr = Array.of_list !base in
      let m = Array.length arr in
      for i = 0 to m - 1 do
        List.iter
          (fun f -> if not (List.mem f !base) then novas := f :: !novas)
          (fatora arr.(i));
        for j = i + 1 to m - 1 do
          List.iter
            (fun r ->
              if not (List.mem r !base) then novas := r :: !novas)
            (resolve_clausulas arr.(i) arr.(j))
        done
      done;
      (* resolução de uma cláusula com ela mesma (dois literais) *)
      for i = 0 to m - 1 do
        List.iter
          (fun r -> if not (List.mem r !base) then novas := r :: !novas)
          (resolve_clausulas arr.(i) arr.(i))
      done;
      if !novas = [] then Nao_refutado (List.length !base)
      else (
        geradas := !geradas + List.length !novas;
        base := !base @ !novas;
        rodada (n + 1))
  in
  if List.mem [] !base then Refutado !geradas else rodada 0

(* Resolução proposicional: converte a CNF em cláusulas de literais
   com predicados de aridade 0. *)
let resolucao_proposicional (cnf : Proposicional.cnf) =
  let clausulas =
    List.map
      (List.map (fun (v, pos) -> (pos, v, [])))
      cnf
  in
  resolucao clausulas
