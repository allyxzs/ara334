(* demo.ml — demonstração determinística do ARA 334.
   ARA 334 — Lógica Matemática, por allyxzs.
   Todos os números e textos são calculados pelo código (não há valores
   fixos): o bloco de demo do README é byte a byte igual a esta saída. *)

open Proposicional

let prova_p_implica_p =
  "alvo: p -> p\n1. p [hip]\n2. p -> p [->I, 1, 1]\n"

let texto () =
  let buf = Buffer.create 2048 in
  let p s =
    Buffer.add_string buf s;
    Buffer.add_char buf '\n'
  in
  p "ARA 334 — Lógica Matemática";
  p "A verdade, passo a passo.";
  p "";
  (* Tabela-verdade de p -> q *)
  let f_imp = parse "p -> q" in
  p "== Tabela-verdade: p -> q ==";
  p "p | q | p -> q";
  List.iter
    (fun (valoracao, r) ->
      let v nome = if List.assoc nome valoracao then "V" else "F" in
      p
        (v "p" ^ " | " ^ v "q" ^ " | "
        ^ if r then "V" else "F"))
    (tabela f_imp);
  p "";
  (* Tautologias clássicas *)
  p "== Tautologias ==";
  List.iter
    (fun s ->
      let f = parse s in
      p (mostra f ^ ": " ^ texto_classificacao (classifica f)))
    [ "p -> p"; "~(p & ~p)"; "(p -> q) <-> (~q -> ~p)"; "((p -> q) & p) -> q" ];
  p "";
  (* DPLL *)
  p "== DPLL ==";
  let f_unsat = parse "(p | q) & (~p | q) & ~q" in
  (match sat f_unsat with
   | Unsat -> p (mostra f_unsat ^ ": UNSAT")
   | Sat m -> p (mostra f_unsat ^ ": SAT — modelo: " ^ mostra_modelo m));
  let f_sat = parse "(p | q) & ~p" in
  (match sat f_sat with
   | Unsat -> p (mostra f_sat ^ ": UNSAT")
   | Sat m -> p (mostra f_sat ^ ": SAT — modelo: " ^ mostra_modelo m));
  p "";
  (* CNF *)
  p "== Forma normal conjuntiva ==";
  let f_cnf = parse "p -> q" in
  p (mostra f_cnf ^ "  ≡  " ^ mostra_cnf (cnf_of f_cnf));
  let f_cnf2 = parse "(p -> q) & (q -> r)" in
  p ("CNF de " ^ mostra f_cnf2 ^ ": " ^ mostra_cnf (cnf_of f_cnf2));
  p "";
  (* Unificação *)
  p "== Unificação ==";
  let t1 = Primeira_ordem.parse_termo "f(x, g(y))" in
  let t2 = Primeira_ordem.parse_termo "f(a, g(b))" in
  (match Primeira_ordem.unifica t1 t2 with
   | Some s ->
       p
         (Primeira_ordem.mostra_termo t1
         ^ " ~ "
         ^ Primeira_ordem.mostra_termo t2
         ^ ": "
         ^ Primeira_ordem.mostra_subst s)
   | None ->
       p
         (Primeira_ordem.mostra_termo t1
         ^ " ~ "
         ^ Primeira_ordem.mostra_termo t2
         ^ ": não unificáveis"));
  p "";
  (* Resolução *)
  p "== Resolução ==";
  let clausulas : Primeira_ordem.clausula_fol list =
    [
      [ (true, "P", [ Primeira_ordem.Constante "a" ]) ];
      [
        (false, "P", [ Primeira_ordem.Variavel "x" ]);
        (true, "Q", [ Primeira_ordem.Variavel "x" ]);
      ];
      [ (false, "Q", [ Primeira_ordem.Constante "a" ]) ];
    ]
  in
  (match Primeira_ordem.resolucao clausulas with
   | Primeira_ordem.Refutado n ->
       p
         ("{P(a), ¬P(x) ∨ Q(x), ¬Q(a)}: refutação encontrada (" ^ string_of_int n
        ^ " cláusulas geradas)")
   | Primeira_ordem.Nao_refutado n ->
       p
         ("{P(a), ¬P(x) ∨ Q(x), ¬Q(a)}: sem refutação (" ^ string_of_int n
        ^ " cláusulas)"));
  p "";
  (* Dedução natural *)
  p "== Dedução natural ==";
  (try
     let alvo, passos = Deducao.parse_prova prova_p_implica_p in
     match Deducao.verifica alvo passos with
     | Deducao.Valida n ->
         p
           ("Prova de " ^ mostra alvo ^ ": válida (" ^ string_of_int n
          ^ " passos)")
     | Deducao.Invalida (n, msg) ->
         p
           ("Prova de " ^ mostra alvo ^ ": inválida no passo "
          ^ string_of_int n ^ ": " ^ msg)
   with Proposicional.Erro_parse msg -> p ("Prova de p -> p: erro de parse: " ^ msg));
  Buffer.contents buf

let mostra () = print_string (texto ())
