(* test_ara334.ml — testes do ARA 334.
   Rode na raiz do projeto: make test
   Sai com código 1 se algum teste falhar. *)

open Proposicional

let total = ref 0
let passou = ref 0
let falhas = ref []

let teste nome cond =
  incr total;
  if cond then incr passou
  else (
    falhas := nome :: !falhas;
    print_endline ("FALHOU: " ^ nome))

let eq_str nome a b = teste nome (a = b)
let eq_int nome a b = teste nome (a = b)

let contem texto pedaco =
  let n = String.length texto and m = String.length pedaco in
  let rec busca i =
    if i + m > n then false
    else if String.sub texto i m = pedaco then true
    else busca (i + 1)
  in
  busca 0

let contem_t nome texto pedaco = teste nome (contem texto pedaco)

(* ---------- Parser e precedência ---------- *)

let () =
  eq_str "parser: p -> q"
    (mostra (parse "p -> q"))
    "p → q";
  teste "parser: p -> q & r é p -> (q & r)"
    (parse "p -> q & r" = Imp (Var "p", E (Var "q", Var "r")));
  teste "parser: p & q | r é (p & q) | r"
    (parse "p & q | r" = Ou (E (Var "p", Var "q"), Var "r"));
  teste "parser: ~p & q é (~p) & q"
    (parse "~p & q" = E (Nao (Var "p"), Var "q"));
  teste "parser: p <-> q -> r é p <-> (q -> r)"
    (parse "p <-> q -> r" = Iff (Var "p", Imp (Var "q", Var "r")));
  teste "parser: (p -> q) -> r usa parênteses"
    (parse "(p -> q) -> r" = Imp (Imp (Var "p", Var "q"), Var "r"));
  teste "parser: ~~p é dupla negação"
    (parse "~~p" = Nao (Nao (Var "p")));
  eq_str "parser: unicode ¬ ∧ ∨ → ↔"
    (mostra (parse "¬(p ∧ q) → (¬p ∨ ¬q)"))
    "¬(p ∧ q) → ¬p ∨ ¬q";
  eq_str "parser: unicode ↔"
    (mostra (parse "p ↔ q"))
    "p ↔ q";
  let erro_parse =
    try
      let _ = parse "p ->" in
      false
    with Erro_parse _ -> true
  in
  teste "parser: fórmula incompleta dá erro" erro_parse;
  let erro_parse2 =
    try
      let _ = parse "p & & q" in
      false
    with Erro_parse _ -> true
  in
  teste "parser: conectivo duplo dá erro" erro_parse2;
  eq_str "mostra: parênteses mínimos em (p & q) -> r"
    (mostra (parse "(p & q) -> r"))
    "p ∧ q → r";
  eq_str "mostra: p -> (q -> r) é p → q → r (→ associa à direita)"
    (mostra (parse "p -> (q -> r)"))
    "p → q → r";
  eq_str "mostra: ~(p & q)"
    (mostra (parse "~(p & q)"))
    "¬(p ∧ q)"

(* ---------- Tabela-verdade e classificação ---------- *)

let () =
  let tab = tabela (parse "p -> q") in
  eq_int "tabela p->q tem 4 linhas" (List.length tab) 4;
  teste "tabela p->q: V,F é falsa"
    (snd (List.nth tab 1) = false);
  teste "tabela p->q: V,V é verdadeira"
    (snd (List.nth tab 0) = true);
  teste "tabela p->q: F,V é verdadeira"
    (snd (List.nth tab 2) = true);
  teste "tabela p->q: F,F é verdadeira"
    (snd (List.nth tab 3) = true);
  eq_str "variáveis de p -> q"
    (String.concat "," (variaveis (parse "p -> q")))
    "p,q";
  teste "p -> p é tautologia"
    (classifica (parse "p -> p") = Tautologia);
  teste "~(p & ~p) é tautologia"
    (classifica (parse "~(p & ~p)") = Tautologia);
  teste "contrapositiva é tautologia"
    (classifica (parse "(p -> q) <-> (~q -> ~p)") = Tautologia);
  teste "modus ponens é tautologia"
    (classifica (parse "((p -> q) & p) -> q") = Tautologia);
  teste "terceiro excluído é tautologia"
    (classifica (parse "p | ~p") = Tautologia);
  teste "p & ~p é contradição"
    (classifica (parse "p & ~p") = Contradicao);
  teste "p é contingente"
    (classifica (parse "p") = Contingente);
  teste "p & q é satisfatível"
    (satisfativel (parse "p & q"));
  teste "p & ~p é insatisfatível"
    (not (satisfativel (parse "p & ~p")));
  eq_str "texto da classificação: tautologia"
    (texto_classificacao Tautologia)
    "tautologia";
  eq_str "texto da classificação: contradição"
    (texto_classificacao Contradicao)
    "contradição"

(* ---------- NNF e CNF ---------- *)

let () =
  teste "nnf: ~(p -> q) é p & ~q"
    (nnf (parse "~(p -> q)") = E (Var "p", Nao (Var "q")));
  teste "nnf: ~~p é p" (nnf (parse "~~p") = Var "p");
  teste "nnf: ~(p & q) é ~p | ~q"
    (nnf (parse "~(p & q)") = Ou (Nao (Var "p"), Nao (Var "q")));
  teste "cnf: p -> q é (~p | q)"
    (cnf_of (parse "p -> q") = [ [ ("p", false); ("q", true) ] ]);
  teste "cnf: ~(p & q) é (~p | ~q)"
    (cnf_of (parse "~(p & q)") = [ [ ("p", false); ("q", false) ] ]);
  eq_int "cnf: p <-> q tem 2 cláusulas"
    (List.length (cnf_of (parse "p <-> q")))
    2;
  eq_str "mostra_cnf de p -> q"
    (mostra_cnf (cnf_of (parse "p -> q")))
    "(¬p ∨ q)";
  eq_str "mostra_cnf de (p->q)&(q->r)"
    (mostra_cnf (cnf_of (parse "(p -> q) & (q -> r)")))
    "(¬p ∨ q) ∧ (¬q ∨ r)";
  teste "cnf: Falso é [[]]"
    (cnf_of (parse "Falso") = [ [] ]);
  teste "cnf: Verdadeiro é []" (cnf_of (parse "Verdadeiro") = [])

(* ---------- DPLL ---------- *)

let () =
  teste "dpll: (p|q)&(~p|q)&~q é UNSAT"
    (sat (parse "(p | q) & (~p | q) & ~q") = Unsat);
  teste "dpll: (p|q)&~p&~q é UNSAT"
    (sat (parse "(p | q) & ~p & ~q") = Unsat);
  teste "dpll: p & ~p é UNSAT" (sat (parse "p & ~p") = Unsat);
  teste "dpll: (p|q)&~p é SAT com p=F, q=V"
    (sat (parse "(p | q) & ~p") = Sat [ ("p", false); ("q", true) ]);
  teste "dpll: p & q é SAT com p=V, q=V"
    (sat (parse "p & q") = Sat [ ("p", true); ("q", true) ]);
  (match sat (parse "p | ~p") with
   | Sat _ -> teste "dpll: p | ~p é SAT" true
   | Unsat -> teste "dpll: p | ~p é SAT" false);
  teste "dpll: p -> p é SAT (tautologia)"
    (match sat (parse "p -> p") with Sat _ -> true | Unsat -> false);
  eq_str "mostra_modelo"
    (mostra_modelo [ ("p", false); ("q", true) ])
    "p = F, q = V"

(* ---------- Unificação ---------- *)

let () =
  let open Primeira_ordem in
  eq_str "termo: f(x, g(y))"
    (mostra_termo (parse_termo "f(x, g(y))"))
    "f(x, g(y))";
  teste "termo: f(x,g(y)) é função"
    (parse_termo "f(x, g(y))"
    = Funcao ("f", [ Variavel "x"; Funcao ("g", [ Variavel "y" ]) ]));
  teste "termo: a é constante" (parse_termo "a" = Constante "a");
  teste "termo: x1 é variável" (parse_termo "x1" = Variavel "x1");
  teste "unifica: f(x,g(y)) com f(a,g(b)) dá {x↦a, y↦b}"
    (unifica (parse_termo "f(x, g(y))") (parse_termo "f(a, g(b))")
    = Some [ ("x", Constante "a"); ("y", Constante "b") ]);
  teste "unifica: x com f(x) falha (occurs-check)"
    (unifica (parse_termo "x") (parse_termo "f(x)") = None);
  teste "unifica: f(x) com f(g(x)) falha (occurs-check)"
    (unifica (parse_termo "f(x)") (parse_termo "f(g(x))") = None);
  teste "unifica: g(x) com g(h(y)) dá {x↦h(y)}"
    (unifica (parse_termo "g(x)") (parse_termo "g(h(y))")
    = Some [ ("x", Funcao ("h", [ Variavel "y" ])) ]);
  teste "unifica: f(x,x) com f(a,b) falha"
    (unifica (parse_termo "f(x, x)") (parse_termo "f(a, b)") = None);
  teste "unifica: termos iguais dão substituição vazia"
    (unifica (parse_termo "f(a, b)") (parse_termo "f(a, b)") = Some []);
  teste "unifica: f(x) com g(x) falha (símbolos diferentes)"
    (unifica (parse_termo "f(x)") (parse_termo "g(x)") = None);
  eq_str "mostra_subst"
    (mostra_subst [ ("x", Constante "a"); ("y", Constante "b") ])
    "{x ↦ a, y ↦ b}";
  (* Lógica de primeira ordem: parser e impressão *)
  teste "fol: forall x. P(x) -> Q(x)"
    (parse "forall x. P(x) -> Q(x)"
    = ParaTodo
        ( "x",
          Imp
            ( Atom ("P", [ Variavel "x" ]), Atom ("Q", [ Variavel "x" ]) ) ));
  eq_str "fol: mostra ∀x. (P(x) → Q(x))"
    (mostra (parse "forall x. P(x) -> Q(x)"))
    "∀x. (P(x) → Q(x))";
  teste "fol: exists y. Q(y)"
    (parse "exists y. Q(y)" = Existe ("y", Atom ("Q", [ Variavel "y" ])));
  eq_str "fol: unicode ∀ ∃"
    (mostra (parse "∀x. ∃y. P(x, y)"))
    "∀x. ∃y. P(x, y)"

(* ---------- Resolução ---------- *)

let () =
  let open Primeira_ordem in
  teste "resolução: (p|q)&(~p|q)&~q refuta"
    (match
       resolucao_proposicional
         (cnf_of (Proposicional.parse "(p | q) & (~p | q) & ~q"))
     with
     | Refutado _ -> true
     | Nao_refutado _ -> false);
  teste "resolução: p | q não refuta"
    (match resolucao_proposicional (cnf_of (Proposicional.parse "p | q")) with
     | Refutado _ -> false
     | Nao_refutado _ -> true);
  teste "resolução: p & ~p refuta"
    (match resolucao_proposicional (cnf_of (Proposicional.parse "p & ~p")) with
     | Refutado _ -> true
     | Nao_refutado _ -> false);
  let clausulas_fol =
    [
      [ (true, "P", [ Constante "a" ]) ];
      [
        (false, "P", [ Variavel "x" ]);
        (true, "Q", [ Variavel "x" ]);
      ];
      [ (false, "Q", [ Constante "a" ]) ];
    ]
  in
  teste "resolução FOL: de P(a) e ∀x(P(x)→Q(x)) refuta ¬Q(a)"
    (match resolucao clausulas_fol with
     | Refutado _ -> true
     | Nao_refutado _ -> false);
  teste "resolução FOL: só P(a) não refuta"
    (match resolucao [ [ (true, "P", [ Constante "a" ]) ] ] with
     | Refutado _ -> false
     | Nao_refutado _ -> true)

(* ---------- Dedução natural ---------- *)

let prova_pp = "alvo: p -> p\n1. p [hip]\n2. p -> p [->I, 1, 1]\n"

let prova_pp_and =
  "alvo: (p & p) -> p\n1. p & p [hip]\n2. p [&E1, 1]\n3. (p & p) -> p [->I, 1, 2]\n"

let prova_comutativa =
  "alvo: (p | q) -> (q | p)\n\
   1. p | q [hip]\n\
   2. p [hip]\n\
   3. q | p [|I2, 2]\n\
   4. q [hip]\n\
   5. q | p [|I1, 4]\n\
   6. q | p [|E, 1, 2, 3, 4, 5]\n\
   7. (p | q) -> (q | p) [->I, 1, 6]\n"

let prova_raa =
  "alvo: ~~p -> p\n\
   1. ~~p [hip]\n\
   2. ~p [hip]\n\
   3. Falso [~E, 1, 2]\n\
   4. p [RAA, 2, 3]\n\
   5. ~~p -> p [->I, 1, 4]\n"

let prova_invalida_alvo =
  "alvo: p -> q\n1. p [hip]\n2. p -> q [->I, 1, 1]\n"

let prova_invalida_and =
  "alvo: q\n1. p & q [hip]\n2. q [&E1, 1]\n3. q [->I, 1, 2]\n"

let prova_hip_aberta = "alvo: p\n1. p [hip]\n"

let prova_ultima_difere =
  "alvo: p -> p\n1. p [hip]\n2. p [rep, 1]\n"

let verifica_texto texto =
  let alvo, passos = Deducao.parse_prova texto in
  Deducao.verifica alvo passos

let () =
  teste "dedução: prova de p -> p é válida"
    (verifica_texto prova_pp = Deducao.Valida 2);
  teste "dedução: prova de (p&p)->p é válida"
    (verifica_texto prova_pp_and = Deducao.Valida 3);
  teste "dedução: prova da comutatividade da disjunção é válida"
    (verifica_texto prova_comutativa = Deducao.Valida 7);
  teste "dedução: prova de ~~p -> p por RAA é válida"
    (verifica_texto prova_raa = Deducao.Valida 5);
  (match verifica_texto prova_invalida_alvo with
   | Deducao.Invalida (2, _) -> teste "dedução: ->I errado detectado no passo 2" true
   | _ -> teste "dedução: ->I errado detectado no passo 2" false);
  (match verifica_texto prova_invalida_and with
   | Deducao.Invalida (2, _) -> teste "dedução: &E1 errado detectado no passo 2" true
   | _ -> teste "dedução: &E1 errado detectado no passo 2" false);
  (match verifica_texto prova_hip_aberta with
   | Deducao.Invalida (_, _) -> teste "dedução: hipótese não descarregada é inválida" true
   | _ -> teste "dedução: hipótese não descarregada é inválida" false);
  (match verifica_texto prova_ultima_difere with
   | Deducao.Invalida (2, _) -> teste "dedução: última linha diferente do alvo é inválida" true
   | _ -> teste "dedução: última linha diferente do alvo é inválida" false);
  let erro_prova =
    try
      let _ = Deducao.parse_prova "1. p [hip]\n" in
      false
    with Erro_parse _ -> true
  in
  teste "dedução: prova sem alvo dá erro de parse" erro_prova

(* ---------- Web (despachante, sem socket) ---------- *)

let () =
  let st, ct, corpo = Web.responder "GET" "/" "" in
  eq_int "web: GET / retorna 200" st 200;
  contem_t "web: página inicial menciona ARA 334" corpo "ARA 334";
  teste "web: GET / é HTML" (contem ct "text/html");
  let st, _, corpo =
    Web.responder "GET" "/api/tabela" "formula=p%20-%3E%20p"
  in
  eq_int "web: GET /api/tabela retorna 200" st 200;
  contem_t "web: tabela de p->p é tautologia" corpo "tautologia";
  let st, _, _ = Web.responder "GET" "/api/tabela" "" in
  eq_int "web: /api/tabela sem formula retorna 400" st 400;
  let st, _, _ = Web.responder "GET" "/api/tabela" "formula=p%20-%3E" in
  eq_int "web: /api/tabela com fórmula inválida retorna 400" st 400;
  let st, _, corpo =
    Web.responder "GET" "/api/sat"
      "formula=(p%20%7C%20q)%20%26%20(~p%20%7C%20q)%20%26%20~q"
  in
  eq_int "web: GET /api/sat retorna 200" st 200;
  contem_t "web: API sat mostra UNSAT" corpo "UNSAT";
  let st, _, corpo =
    Web.responder "GET" "/api/sat" "formula=p%20%7C%20q"
  in
  contem_t "web: API sat mostra SAT" corpo "SAT";
  eq_int "web: GET /api/sat p|q retorna 200" st 200;
  let st, _, corpo =
    Web.responder "GET" "/api/cnf" "formula=p%20-%3E%20q"
  in
  eq_int "web: GET /api/cnf retorna 200" st 200;
  contem_t "web: API cnf mostra ~p" corpo "¬p";
  let st, _, corpo =
    Web.responder "GET" "/api/unificar" "t1=f(x,g(y))&t2=f(a,g(b))"
  in
  eq_int "web: GET /api/unificar retorna 200" st 200;
  contem_t "web: API unificar mostra substituição" corpo "\"x\":\"a\"";
  let st, _, _ = Web.responder "GET" "/api/unificar" "t1=f(x)" in
  eq_int "web: /api/unificar sem t2 retorna 400" st 400;
  let st, _, corpo =
    Web.responder "GET" "/api/arvore.svg" "formula=p%20-%3E%20q"
  in
  eq_int "web: GET /api/arvore.svg retorna 200" st 200;
  contem_t "web: arvore.svg é um SVG" corpo "<svg";
  contem_t "web: arvore.svg menciona a fórmula" corpo "p → q";
  let st, _, _ = Web.responder "GET" "/api/inexistente" "" in
  eq_int "web: rota desconhecida retorna 404" st 404;
  let st, _, _ = Web.responder "POST" "/" "" in
  eq_int "web: POST retorna 405" st 405

(* ---------- CLI ---------- *)

let le_arquivo caminho =
  let ic = open_in caminho in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let () =
  let dir = "/tmp/ara334-test-" ^ string_of_int (Unix.getpid ()) in
  Unix.mkdir dir 0o700;
  let roda cmd saida =
    Sys.command ("./bin/ara334 " ^ cmd ^ " > " ^ dir ^ "/" ^ saida ^ " 2>/dev/null")
  in
  teste "CLI: bin/ara334 é executável"
    (Sys.command "test -x ./bin/ara334" = 0);
  let _ = roda "--version" "v.txt" in
  eq_str "CLI: --version imprime ARA 334 1.0.0"
    (le_arquivo (dir ^ "/v.txt"))
    "ARA 334 1.0.0\n";
  let _ = roda "demo" "d1.txt" in
  let _ = roda "demo" "d2.txt" in
  eq_str "CLI: demo é determinística"
    (le_arquivo (dir ^ "/d1.txt"))
    (le_arquivo (dir ^ "/d2.txt"));
  contem_t "CLI: demo menciona o slogan"
    (le_arquivo (dir ^ "/d1.txt"))
    "A verdade, passo a passo.";
  contem_t "CLI: demo mostra UNSAT"
    (le_arquivo (dir ^ "/d1.txt"))
    "UNSAT";
  let _ = roda "tabela \"p -> q\"" "t.txt" in
  contem_t "CLI: tabela p->q é contingente"
    (le_arquivo (dir ^ "/t.txt"))
    "contingente";
  teste "CLI: comando inválido sai com código não-zero"
    (Sys.command "./bin/ara334 comando-invalido >/dev/null 2>&1" <> 0);
  teste "CLI: sem comando sai com código não-zero"
    (Sys.command "./bin/ara334 >/dev/null 2>&1" <> 0);
  teste "CLI: fórmula inválida sai com código não-zero"
    (Sys.command "./bin/ara334 tabela \"p ->\" >/dev/null 2>&1" <> 0);
  let _ = Sys.command ("rm -rf " ^ dir) in
  ()

(* ---------- README e SVG ---------- *)

let () =
  let readme = le_arquivo "README.md" in
  let bloco =
    let inicio = "```text\n" in
    let rec acha i =
      if i + String.length inicio > String.length readme then None
      else if String.sub readme i (String.length inicio) = inicio then
        Some (i + String.length inicio)
      else acha (i + 1)
    in
    match acha 0 with
    | None -> None
    | Some ini ->
        let rec acha_fim i =
          if i + 3 > String.length readme then None
          else if String.sub readme i 3 = "```" then Some i
          else acha_fim (i + 1)
        in
        (match acha_fim ini with
         | None -> None
         | Some fim -> Some (String.sub readme ini (fim - ini)))
  in
  (match bloco with
   | None -> teste "README tem bloco de demo em ```text" false
   | Some b ->
       teste "README tem bloco de demo em ```text" true;
       eq_str "bloco de demo do README é igual à saída real" b (Demo.texto ()));
  let svg_gerado =
    Proposicional.svg_arvore (parse "(p -> q) -> (~q -> ~p)")
  in
  eq_str "assets/arvore.svg é igual à saída do gerador"
    (le_arquivo "assets/arvore.svg")
    svg_gerado

(* ---------- Resumo ---------- *)

let () =
  Printf.printf "\n%d/%d testes passaram\n" !passou !total;
  if !falhas <> [] then (
    print_endline "Falhas:";
    List.iter (fun f -> print_endline ("  - " ^ f)) (List.rev !falhas);
    exit 1)
