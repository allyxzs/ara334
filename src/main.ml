(* Linguagem principal: OCaml. *)
(* main.ml — CLI do ARA 334.
   ARA 334 — Lógica Matemática, por allyxzs.
   Uso: bin/ara334 <comando> [argumentos]
   Comandos: demo, --version, tabela, sat, cnf, unificar, provar, serve.
   Uso inválido sai com código 1 e mensagem em português. *)

open Proposicional

let versao = "ARA 334 1.0.0"

let uso () =
  prerr_endline "Uso: bin/ara334 <comando> [argumentos]";
  prerr_endline "";
  prerr_endline "Comandos:";
  prerr_endline "  demo                  mostra a demonstração do ARA 334";
  prerr_endline "  --version             mostra a versão";
  prerr_endline "  tabela <fórmula>      tabela-verdade e classificação";
  prerr_endline "  sat <fórmula>         decide SAT/UNSAT por DPLL";
  prerr_endline "  cnf <fórmula>         forma normal conjuntiva";
  prerr_endline "  unificar <t1> <t2>    unificação de Robinson";
  prerr_endline
    "  provar <arquivo>      verifica uma prova em dedução natural";
  prerr_endline
    "  provar \"alvo: ...; 1. ...\"  prova inline (linhas separadas por ;)";
  prerr_endline "  serve [--port 3340]   sobe o servidor web local";
  prerr_endline "";
  prerr_endline
    "Conectivos: ~ (não), & (e), | (ou), -> (implica), <-> (se e somente se).";
  prerr_endline "Exemplo: bin/ara334 tabela \"p -> q\""

let erro msg =
  prerr_endline ("erro: " ^ msg);
  1

let com_formula nome texto f =
  try
    let formula = parse texto in
    f formula;
    0
  with Erro_parse msg -> erro (nome ^ ": fórmula inválida: " ^ msg)

let cmd_tabela texto =
  com_formula "tabela" texto (fun f ->
      let vs = variaveis f in
      print_endline
        (String.concat " | " vs ^ (if vs = [] then "" else " | ") ^ mostra f);
      List.iter
        (fun (valoracao, r) ->
          let partes =
            List.map
              (fun v -> if List.assoc v valoracao then "V" else "F")
              vs
          in
          let linha =
            String.concat " | " partes
            ^ (if vs = [] then "" else " | ")
            ^ if r then "V" else "F"
          in
          print_endline linha)
        (tabela f);
      print_endline
        (mostra f ^ ": " ^ texto_classificacao (classifica f)
        ^ if satisfativel f then " (satisfatível)" else " (insatisfatível)"))

let cmd_sat texto =
  com_formula "sat" texto (fun f ->
      match sat f with
      | Sat modelo ->
          print_endline (mostra f ^ ": SAT — modelo: " ^ mostra_modelo modelo)
      | Unsat -> print_endline (mostra f ^ ": UNSAT"))

let cmd_cnf texto =
  com_formula "cnf" texto (fun f ->
      print_endline (mostra f ^ "  ≡  " ^ mostra_cnf (cnf_of f)))

let cmd_unificar t1_texto t2_texto =
  try
    let t1 = Primeira_ordem.parse_termo t1_texto in
    let t2 = Primeira_ordem.parse_termo t2_texto in
    (match Primeira_ordem.unifica t1 t2 with
     | Some s ->
         print_endline
           (Primeira_ordem.mostra_termo t1
           ^ " ~ "
           ^ Primeira_ordem.mostra_termo t2
           ^ ": "
           ^ Primeira_ordem.mostra_subst s);
         0
     | None ->
         print_endline
           (Primeira_ordem.mostra_termo t1
           ^ " ~ "
           ^ Primeira_ordem.mostra_termo t2
           ^ ": não unificáveis");
         0)
  with Primeira_ordem.Erro_parse msg -> erro ("unificar: termo inválido: " ^ msg)

let cmd_provar arg =
  let texto =
    if Sys.file_exists arg then (
      let ic = open_in arg in
      let n = in_channel_length ic in
      let s = really_input_string ic n in
      close_in ic;
      s)
    else String.concat "\n" (String.split_on_char ';' arg)
  in
  try
    let alvo, passos = Deducao.parse_prova texto in
    match Deducao.verifica alvo passos with
    | Deducao.Valida n ->
        print_endline
          ("Prova de " ^ mostra alvo ^ ": válida (" ^ string_of_int n
         ^ " passos)");
        0
    | Deducao.Invalida (n, msg) ->
        print_endline
          ("Prova de " ^ mostra alvo ^ ": inválida no passo "
         ^ string_of_int n ^ ": " ^ msg);
        1
  with Erro_parse msg -> erro ("provar: " ^ msg)

let main args =
  match args with
  | [] ->
      uso ();
      1
  | [ "--version" ] ->
      print_endline versao;
      0
  | [ "demo" ] ->
      Demo.mostra ();
      0
  | [ "tabela"; texto ] -> cmd_tabela texto
  | [ "sat"; texto ] -> cmd_sat texto
  | [ "cnf"; texto ] -> cmd_cnf texto
  | [ "unificar"; t1; t2 ] -> cmd_unificar t1 t2
  | [ "provar"; arg ] -> cmd_provar arg
  | "serve" :: resto -> (
      match resto with
      | [] ->
          Web.serve 3340;
          0
      | [ "--port"; porta_texto ] -> (
          match int_of_string_opt porta_texto with
          | Some porta ->
              Web.serve porta;
              0
          | None -> erro "porta inválida")
      | _ -> erro "uso: bin/ara334 serve [--port 3340]")
  | [ cmd ] -> erro ("comando desconhecido: " ^ cmd)
  | _ ->
      uso ();
      1

let () =
  let args = Array.to_list Sys.argv |> List.tl in
  exit (main args)
