(* web.ml — API HTTP do ARA 334 e servidor com Unix (stdlib).
   ARA 334 — Lógica Matemática, por allyxzs.
   O servidor ouve só em 127.0.0.1. O despachante responder() é puro e
   testável sem socket.

   Rotas: / /api/tabela /api/sat /api/cnf /api/unificar /api/arvore.svg
   Contrato: 400 sem parâmetro ou com parâmetro inválido, 404 rota
   desconhecida, 405 não-GET. *)

open Proposicional

let status_texto = function
  | 200 -> "OK"
  | 400 -> "Bad Request"
  | 404 -> "Not Found"
  | 405 -> "Method Not Allowed"
  | _ -> "OK"

(* ---------- Query string ---------- *)

let decodifica_url s =
  let buf = Buffer.create (String.length s) in
  let n = String.length s in
  let i = ref 0 in
  let hex c =
    if c >= '0' && c <= '9' then Char.code c - Char.code '0'
    else if c >= 'a' && c <= 'f' then Char.code c - Char.code 'a' + 10
    else if c >= 'A' && c <= 'F' then Char.code c - Char.code 'A' + 10
    else -1
  in
  while !i < n do
    let c = s.[!i] in
    if c = '+' then (Buffer.add_char buf ' '; incr i)
    else if c = '%' && !i + 2 < n then
      let h1 = hex s.[!i + 1] and h2 = hex s.[!i + 2] in
      if h1 >= 0 && h2 >= 0 then (
        Buffer.add_char buf (Char.chr (h1 * 16 + h2));
        i := !i + 3)
      else (Buffer.add_char buf c; incr i)
    else (Buffer.add_char buf c; incr i)
  done;
  Buffer.contents buf

let parametros query =
  let p = ref [] in
  if query <> "" then
    List.iter
      (fun par ->
        match String.index_opt par '=' with
        | Some idx ->
            let k = decodifica_url (String.sub par 0 idx) in
            let v =
              decodifica_url
                (String.sub par (idx + 1) (String.length par - idx - 1))
            in
            p := (k, v) :: !p
        | None -> p := (decodifica_url par, "") :: !p)
      (String.split_on_char '&' query);
  !p

let busca_param params nome =
  try Some (List.assoc nome params) with Not_found -> None

(* ---------- Respostas ---------- *)

let json_ok dados = (200, "application/json; charset=utf-8", Json.codifica dados)

let json_erro status mensagem =
  ( status,
    "application/json; charset=utf-8",
    Json.codifica (Json.objeto [ ("erro", Json.texto mensagem) ]) )

let json_formula f = Json.texto (mostra f)

let json_valoracao valoracao =
  Json.objeto
    (List.map (fun (v, b) -> (v, Json.booleano b)) valoracao)

let pagina_inicial () =
  let linhas =
    [
      "<!DOCTYPE html>";
      "<html lang=\"pt-BR\">";
      "<head>";
      "<meta charset=\"utf-8\">";
      "<title>ARA 334 — Lógica Matemática</title>";
      "</head>";
      "<body>";
      "<h1>ARA 334 — Lógica Matemática</h1>";
      "<p><em>A verdade, passo a passo.</em></p>";
      "<p>Agente de lógica matemática em OCaml, por allyxzs. Lógica \
       proposicional (tabela-verdade, CNF, DPLL), lógica de primeira \
       ordem (unificação, resolução) e verificação de provas em \
       dedução natural.</p>";
      "<h2>API</h2>";
      "<ul>";
      "<li><code>/api/tabela?formula=p%20-%3E%20q</code> — tabela-verdade \
       e classificação</li>";
      "<li><code>/api/sat?formula=p%20%7C%20q</code> — DPLL (SAT/UNSAT)</li>";
      "<li><code>/api/cnf?formula=p%20-%3E%20q</code> — forma normal \
       conjuntiva</li>";
      "<li><code>/api/unificar?t1=f(x,g(y))&amp;t2=f(a,g(b))</code> — \
       unificação de Robinson</li>";
      "<li><code>/api/arvore.svg?formula=(p%20-%3E%20q)%20-%3E%20(~q%20-%3E%20~p)</code> \
       — árvore sintática em SVG</li>";
      "</ul>";
      "<p>Exemplos: p → p é tautologia; (p ∨ q) ∧ (¬p ∨ q) ∧ ¬q é \
       UNSAT; f(x, g(y)) unifica com f(a, g(b)) em {x ↦ a, y ↦ b}.</p>";
      "</body>";
      "</html>";
      "";
    ]
  in
  String.concat "\n" linhas

(* ---------- Despachante ---------- *)

let responder metodo caminho query =
  if metodo <> "GET" then
    json_erro 405 "método não permitido, use GET"
  else if caminho = "/" then
    (200, "text/html; charset=utf-8", pagina_inicial ())
  else if caminho = "/api/tabela" then
    let params = parametros query in
    (match busca_param params "formula" with
     | None | Some "" ->
         json_erro 400 "parâmetro formula é obrigatório"
     | Some texto -> (
         try
           let f = parse texto in
           let tab = tabela f in
           json_ok
             (Json.objeto
                [
                  ("formula", json_formula f);
                  ("variaveis",
                   Json.lista (List.map Json.texto (variaveis f)));
                  ("tabela",
                   Json.lista
                     (List.map
                        (fun (valoracao, r) ->
                          Json.objeto
                            [
                              ("valoracao", json_valoracao valoracao);
                              ("resultado", Json.booleano r);
                            ])
                        tab));
                  ("classificacao",
                   Json.texto (texto_classificacao (classifica f)));
                  ("satisfativel", Json.booleano (satisfativel f));
                ])
         with Erro_parse msg -> json_erro 400 ("fórmula inválida: " ^ msg)))
  else if caminho = "/api/sat" then
    let params = parametros query in
    (match busca_param params "formula" with
     | None | Some "" ->
         json_erro 400 "parâmetro formula é obrigatório"
     | Some texto -> (
         try
           let f = parse texto in
           match sat f with
           | Sat modelo ->
               json_ok
                 (Json.objeto
                    [
                      ("formula", json_formula f);
                      ("resultado", Json.texto "SAT");
                      ( "modelo",
                        Json.objeto
                          (List.map
                             (fun (v, b) -> (v, Json.booleano b))
                             modelo) );
                    ])
           | Unsat ->
               json_ok
                 (Json.objeto
                    [
                      ("formula", json_formula f);
                      ("resultado", Json.texto "UNSAT");
                      ("modelo", Json.nulo);
                    ])
         with Erro_parse msg -> json_erro 400 ("fórmula inválida: " ^ msg)))
  else if caminho = "/api/cnf" then
    let params = parametros query in
    (match busca_param params "formula" with
     | None | Some "" ->
         json_erro 400 "parâmetro formula é obrigatório"
     | Some texto -> (
         try
           let f = parse texto in
           let c = cnf_of f in
           json_ok
             (Json.objeto
                [
                  ("formula", json_formula f);
                  ("cnf_texto", Json.texto (mostra_cnf c));
                  ( "cnf",
                    Json.lista
                      (List.map
                         (fun cl ->
                           Json.lista
                             (List.map
                                (fun (v, pos) ->
                                  Json.objeto
                                    [
                                      ("var", Json.texto v);
                                      ("positiva", Json.booleano pos);
                                    ])
                                cl))
                         c) );
                ])
         with Erro_parse msg -> json_erro 400 ("fórmula inválida: " ^ msg)))
  else if caminho = "/api/unificar" then
    let params = parametros query in
    let t1 = busca_param params "t1" in
    let t2 = busca_param params "t2" in
    (match (t1, t2) with
     | Some a, Some b when a <> "" && b <> "" -> (
         try
           let termo1 = Primeira_ordem.parse_termo a in
           let termo2 = Primeira_ordem.parse_termo b in
           match Primeira_ordem.unifica termo1 termo2 with
           | Some s ->
               json_ok
                 (Json.objeto
                    [
                      ("t1", Json.texto (Primeira_ordem.mostra_termo termo1));
                      ("t2", Json.texto (Primeira_ordem.mostra_termo termo2));
                      ("unifica", Json.booleano true);
                      ( "substituicao",
                        Json.objeto
                          (List.map
                             (fun (v, t) ->
                               (v, Json.texto (Primeira_ordem.mostra_termo t)))
                             s) );
                    ])
           | None ->
               json_ok
                 (Json.objeto
                    [
                      ("t1", Json.texto (Primeira_ordem.mostra_termo termo1));
                      ("t2", Json.texto (Primeira_ordem.mostra_termo termo2));
                      ("unifica", Json.booleano false);
                      ("substituicao", Json.nulo);
                    ])
         with Primeira_ordem.Erro_parse msg ->
           json_erro 400 ("termo inválido: " ^ msg))
     | _ -> json_erro 400 "parâmetros t1 e t2 são obrigatórios")
  else if caminho = "/api/arvore.svg" then
    let params = parametros query in
    (match busca_param params "formula" with
     | None | Some "" ->
         json_erro 400 "parâmetro formula é obrigatório"
     | Some texto -> (
         try
           let f = parse texto in
           (200, "image/svg+xml; charset=utf-8", svg_arvore f)
         with Erro_parse msg -> json_erro 400 ("fórmula inválida: " ^ msg)))
  else json_erro 404 "rota desconhecida"

(* ---------- Servidor HTTP ---------- *)

let resposta_http status tipo corpo =
  "HTTP/1.1 " ^ string_of_int status ^ " " ^ status_texto status ^ "\r\n"
  ^ "Content-Type: " ^ tipo ^ "\r\n"
  ^ "Content-Length: " ^ string_of_int (String.length corpo) ^ "\r\n"
  ^ "Connection: close\r\n\r\n" ^ corpo

let serve porta =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.setsockopt sock Unix.SO_REUSEADDR true;
  Unix.bind sock
    (Unix.ADDR_INET (Unix.inet_addr_of_string "127.0.0.1", porta));
  Unix.listen sock 16;
  Printf.printf "ARA 334 servindo em http://127.0.0.1:%d\n%!" porta;
  print_endline "Pressione Ctrl+C para parar.";
  while true do
    let (cli, _) = Unix.accept sock in
    (try
       let ic = Unix.in_channel_of_descr cli in
       let oc = Unix.out_channel_of_descr cli in
       let linha =
         try input_line ic with End_of_file -> ""
       in
       (* Lê os cabeçalhos até a linha vazia. *)
       let rec le_cabecalhos () =
         try
           let l = input_line ic in
           if l = "" || l = "\r" then () else le_cabecalhos ()
         with End_of_file -> ()
       in
       le_cabecalhos ();
       let metodo, alvo =
         match String.split_on_char ' ' linha with
         | m :: a :: _ -> (m, a)
         | _ -> ("", "")
       in
       let caminho, query =
         match String.index_opt alvo '?' with
         | Some idx ->
             ( String.sub alvo 0 idx,
               String.sub alvo (idx + 1) (String.length alvo - idx - 1) )
         | None -> (alvo, "")
       in
       let status, tipo, corpo = responder metodo caminho query in
       output_string oc (resposta_http status tipo corpo);
       flush oc
     with _ -> ());
    (try Unix.close cli with _ -> ())
  done
