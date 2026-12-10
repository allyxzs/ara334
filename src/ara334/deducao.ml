(* deducao.ml — verificação de provas em dedução natural.
   ARA 334 — Lógica Matemática, por allyxzs.

   Formato da prova (texto):
     alvo: <fórmula>
     1. <fórmula> [hip]
     2. <fórmula> [->I, 1, 1]
     ...

   Regras: hip, &I, &E1, &E2, |I1, |I2, |E, ->I, ->E, ~I, ~E,
   <->I, <->E1, <->E2, RAA, rep.
   Os nomes aceitam os símbolos unicode (∧I, →E, ...) ou ASCII.
   Hipóteses abrem subprovas; ->I, ~I e RAA descarregam a hipótese
   mais recente; |E descarrega as duas hipóteses dos dois casos.
   Uma prova só é válida quando todas as hipóteses foram descarregadas
   e a última linha é a fórmula-alvo. *)

open Proposicional

type regra =
  | Hip
  | AndI
  | AndE1
  | AndE2
  | OrI1
  | OrI2
  | OrE
  | ImpI
  | ImpE
  | NotI
  | NotE
  | IffI
  | IffE1
  | IffE2
  | RAA
  | Rep

type passo = { num : int; formula : formula; regra : regra; refs : int list }

type resultado_verificacao =
  | Valida of int
  | Invalida of int * string

exception Invalido of int * string

let regra_de_nome nome =
  let n = String.trim (normaliza nome) in
  match n with
  | "hip" -> Hip
  | "&I" -> AndI
  | "&E1" -> AndE1
  | "&E2" -> AndE2
  | "|I1" -> OrI1
  | "|I2" -> OrI2
  | "|E" -> OrE
  | "->I" -> ImpI
  | "->E" -> ImpE
  | "~I" -> NotI
  | "~E" -> NotE
  | "<->I" -> IffI
  | "<->E1" -> IffE1
  | "<->E2" -> IffE2
  | "RAA" -> RAA
  | "rep" -> Rep
  | _ -> raise (Erro_parse ("regra desconhecida: " ^ nome))

let nome_regra = function
  | Hip -> "hip"
  | AndI -> "∧I"
  | AndE1 -> "∧E1"
  | AndE2 -> "∧E2"
  | OrI1 -> "∨I1"
  | OrI2 -> "∨I2"
  | OrE -> "∨E"
  | ImpI -> "→I"
  | ImpE -> "→E"
  | NotI -> "¬I"
  | NotE -> "¬E"
  | IffI -> "↔I"
  | IffE1 -> "↔E1"
  | IffE2 -> "↔E2"
  | RAA -> "RAA"
  | Rep -> "rep"

(* ---------- Parser da prova ---------- *)

let corta s =
  let n = String.length s in
  let rec ini i = if i >= n then n else if s.[i] = ' ' || s.[i] = '\t' then ini (i + 1) else i in
  let rec fim i = if i <= 0 then 0 else if s.[i - 1] = ' ' || s.[i - 1] = '\t' || s.[i - 1] = '\r' then fim (i - 1) else i in
  let a = ini 0 and b = fim n in
  if b <= a then "" else String.sub s a (b - a)

let divide_linhas texto =
  let linhas = String.split_on_char '\n' texto in
  List.filter (fun l -> let t = corta l in t <> "" && t.[0] <> '#') linhas

let parse_passo linha =
  (* Formato: N. <fórmula> [<regra>, r1, r2, ...] *)
  let ponto =
    try String.index linha '.' with Not_found ->
      raise (Erro_parse ("linha sem número: " ^ linha))
  in
  let num_texto = corta (String.sub linha 0 ponto) in
  let num =
    try int_of_string num_texto
    with Failure _ -> raise (Erro_parse ("número inválido: " ^ num_texto))
  in
  let resto = corta (String.sub linha (ponto + 1) (String.length linha - ponto - 1)) in
  let abre =
    try String.index resto '[' with Not_found ->
      raise (Erro_parse ("linha sem regra entre colchetes: " ^ linha))
  in
  let formula_texto = corta (String.sub resto 0 abre) in
  let fecha =
    try String.index resto ']' with Not_found ->
      raise (Erro_parse ("linha sem ']' de fechamento: " ^ linha))
  in
  let dentro = String.sub resto (abre + 1) (fecha - abre - 1) in
  let partes =
    List.map corta (String.split_on_char ',' dentro)
    |> List.filter (fun x -> x <> "")
  in
  let regra_nome, refs_texto =
    match partes with
    | [] -> raise (Erro_parse ("regra vazia na linha: " ^ linha))
    | r :: refs -> (r, refs)
  in
  let regra = regra_de_nome regra_nome in
  let refs =
    List.map
      (fun t ->
        try int_of_string t
        with Failure _ -> raise (Erro_parse ("referência inválida: " ^ t)))
      refs_texto
  in
  let formula =
    try parse formula_texto
    with Erro_parse msg ->
      raise (Erro_parse ("fórmula inválida na linha " ^ string_of_int num ^ ": " ^ msg))
  in
  { num; formula; regra; refs }

let parse_prova texto =
  let linhas = divide_linhas texto in
  match linhas with
  | [] -> raise (Erro_parse "prova vazia")
  | primeira :: resto ->
      let alvo_texto =
        let t = corta primeira in
        if String.length t >= 5 && String.sub t 0 5 = "alvo:" then
          corta (String.sub t 5 (String.length t - 5))
        else if String.length t >= 7 && String.sub t 0 7 = "Provar:" then
          corta (String.sub t 7 (String.length t - 7))
        else
          raise
            (Erro_parse
               "a primeira linha deve ser 'alvo: <fórmula>'")
      in
      let alvo =
        try parse alvo_texto
        with Erro_parse msg ->
          raise (Erro_parse ("fórmula-alvo inválida: " ^ msg))
      in
      let passos = List.map parse_passo resto in
      (alvo, passos)

(* ---------- Verificação ---------- *)

let verifica alvo passos =
  let formulas = Hashtbl.create 32 in
  let ativas = ref [] in
  let abertas = ref [] in
  let busca n =
    if not (List.mem n !ativas) then None
    else try Some (Hashtbl.find formulas n) with Not_found -> None
  in
  let erro n msg = raise (Invalido (n, msg)) in
  let exige_ref p n =
    match busca n with
    | Some f -> f
    | None ->
        erro p.num
          ("a linha " ^ string_of_int n
         ^ " não está disponível (fora de escopo ou inexistente)")
  in
  let exige_nrefs p esperado =
    if List.length p.refs <> esperado then
      erro p.num
        ("a regra " ^ nome_regra p.regra ^ " usa " ^ string_of_int esperado
       ^ " referência(s)")
  in
  (* Descarrega a hipótese h: saem de escopo as linhas do subprova
     dela, isto é, de h até a próxima hipótese ainda aberta (ou o fim). *)
  let descarrega h =
    let limite =
      List.fold_left
        (fun acc n -> if n > h && n < acc then n else acc)
        max_int !abertas
    in
    ativas := List.filter (fun n -> n < h || n >= limite) !ativas;
    abertas := List.filter (fun n -> n <> h) !abertas
  in
  let topo_hipotese p =
    match !abertas with
    | [] -> erro p.num "não há hipótese aberta para descarregar"
    | h :: _ -> h
  in
  let verifica_passo p =
    match p.regra with
    | Hip ->
        exige_nrefs p 0;
        abertas := p.num :: !abertas
    | Rep ->
        exige_nrefs p 1;
        let fa = exige_ref p (List.hd p.refs) in
        if fa <> p.formula then
          erro p.num "a fórmula repetida difere da linha referenciada"
    | AndI ->
        exige_nrefs p 2;
        let fa = exige_ref p (List.nth p.refs 0) in
        let fb = exige_ref p (List.nth p.refs 1) in
        (match p.formula with
         | E (x, y) when x = fa && y = fb -> ()
         | _ ->
             erro p.num
               "a conclusão não é a conjunção das linhas referenciadas")
    | AndE1 ->
        exige_nrefs p 1;
        (match exige_ref p (List.hd p.refs) with
         | E (x, _) when x = p.formula -> ()
         | E _ -> erro p.num "a conclusão não é o lado esquerdo da conjunção"
         | _ -> erro p.num "a linha referenciada não é uma conjunção")
    | AndE2 ->
        exige_nrefs p 1;
        (match exige_ref p (List.hd p.refs) with
         | E (_, y) when y = p.formula -> ()
         | E _ -> erro p.num "a conclusão não é o lado direito da conjunção"
         | _ -> erro p.num "a linha referenciada não é uma conjunção")
    | OrI1 ->
        exige_nrefs p 1;
        let fa = exige_ref p (List.hd p.refs) in
        (match p.formula with
         | Ou (x, _) when x = fa -> ()
         | _ ->
             erro p.num
               "a conclusão não é uma disjunção com o lado esquerdo referenciado")
    | OrI2 ->
        exige_nrefs p 1;
        let fa = exige_ref p (List.hd p.refs) in
        (match p.formula with
         | Ou (_, y) when y = fa -> ()
         | _ ->
             erro p.num
               "a conclusão não é uma disjunção com o lado direito referenciado")
    | OrE ->
        exige_nrefs p 5;
        let d = exige_ref p (List.nth p.refs 0) in
        let h1 = List.nth p.refs 1 in
        let c1 = exige_ref p (List.nth p.refs 2) in
        let h2 = List.nth p.refs 3 in
        let c2 = exige_ref p (List.nth p.refs 4) in
        (match d with
         | Ou (a, b) ->
             let fh1 = exige_ref p h1 in
             let fh2 = exige_ref p h2 in
             if fh1 <> a then
               erro p.num "a primeira hipótese não é o lado esquerdo da disjunção";
             if fh2 <> b then
               erro p.num "a segunda hipótese não é o lado direito da disjunção";
             if c1 <> p.formula || c2 <> p.formula then
               erro p.num
                 "os dois casos devem concluir a mesma fórmula da linha";
             (match !abertas with
              | h2' :: h1' :: _ when h2' = h2 && h1' = h1 -> ()
              | _ ->
                  erro p.num
                    "as hipóteses dos dois casos devem ser as duas mais recentes, em ordem");
             descarrega h2;
             descarrega h1
         | _ -> erro p.num "a primeira referência não é uma disjunção")
    | ImpI ->
        exige_nrefs p 2;
        let h = List.nth p.refs 0 in
        let c = exige_ref p (List.nth p.refs 1) in
        if topo_hipotese p <> h then
          erro p.num "a hipótese a descarregar não é a mais recente";
        let fa = exige_ref p h in
        (match p.formula with
         | Imp (x, y) when x = fa && y = c -> descarrega h
         | _ ->
             erro p.num
               "a conclusão não é a implicação da hipótese para a linha derivada")
    | ImpE ->
        exige_nrefs p 2;
        let f1 = exige_ref p (List.nth p.refs 0) in
        let f2 = exige_ref p (List.nth p.refs 1) in
        let ok =
          match (f1, f2) with
          | Imp (a, b), x when x = a && b = p.formula -> true
          | x, Imp (a, b) when x = a && b = p.formula -> true
          | _ -> false
        in
        if not ok then
          erro p.num
            "modus ponens exige uma implicação e o seu antecedente, com a conclusão igual ao consequente"
    | NotI ->
        exige_nrefs p 2;
        let h = List.nth p.refs 0 in
        let c = exige_ref p (List.nth p.refs 1) in
        if topo_hipotese p <> h then
          erro p.num "a hipótese a descarregar não é a mais recente";
        let fa = exige_ref p h in
        if c <> Falso then
          erro p.num "¬I exige derivar Falso dentro da hipótese";
        (match p.formula with
         | Nao x when x = fa -> descarrega h
         | _ ->
             erro p.num "a conclusão não é a negação da hipótese")
    | NotE ->
        exige_nrefs p 2;
        let f1 = exige_ref p (List.nth p.refs 0) in
        let f2 = exige_ref p (List.nth p.refs 1) in
        let ok =
          match (f1, f2) with
          | a, Nao b when a = b -> true
          | Nao b, a when a = b -> true
          | _ -> false
        in
        if not ok then
          erro p.num "¬E exige uma fórmula e a sua negação";
        if p.formula <> Falso then
          erro p.num "¬E conclui Falso"
    | IffI ->
        exige_nrefs p 2;
        let f1 = exige_ref p (List.nth p.refs 0) in
        let f2 = exige_ref p (List.nth p.refs 1) in
        let ok =
          match (f1, f2, p.formula) with
          | Imp (a, b), Imp (c, d), Iff (x, y)
            when a = x && b = y && c = y && d = x ->
              true
          | Imp (a, b), Imp (c, d), Iff (x, y)
            when a = y && b = x && c = x && d = y ->
              true
          | _ -> false
        in
        if not ok then
          erro p.num
            "↔I exige as duas implicações (A→B e B→A) e conclui A↔B"
    | IffE1 ->
        exige_nrefs p 2;
        let f1 = exige_ref p (List.nth p.refs 0) in
        let f2 = exige_ref p (List.nth p.refs 1) in
        let ok =
          match (f1, f2) with
          | Iff (a, b), x when x = a && b = p.formula -> true
          | x, Iff (a, b) when x = a && b = p.formula -> true
          | _ -> false
        in
        if not ok then
          erro p.num
            "↔E1 exige uma bicondicional e o seu lado esquerdo, concluindo o lado direito"
    | IffE2 ->
        exige_nrefs p 2;
        let f1 = exige_ref p (List.nth p.refs 0) in
        let f2 = exige_ref p (List.nth p.refs 1) in
        let ok =
          match (f1, f2) with
          | Iff (a, b), x when x = b && a = p.formula -> true
          | x, Iff (a, b) when x = b && a = p.formula -> true
          | _ -> false
        in
        if not ok then
          erro p.num
            "↔E2 exige uma bicondicional e o seu lado direito, concluindo o lado esquerdo"
    | RAA ->
        exige_nrefs p 2;
        let h = List.nth p.refs 0 in
        let c = exige_ref p (List.nth p.refs 1) in
        if topo_hipotese p <> h then
          erro p.num "a hipótese a descarregar não é a mais recente";
        let fh = exige_ref p h in
        if c <> Falso then erro p.num "RAA exige derivar Falso dentro da hipótese";
        (match fh with
         | Nao x when x = p.formula -> descarrega h
         | _ ->
             erro p.num "RAA exige hipótese ¬A e conclusão A")
  in
  try
    List.iter
      (fun p ->
        verifica_passo p;
        Hashtbl.add formulas p.num p.formula;
        ativas := p.num :: !ativas)
      passos;
    if !abertas <> [] then
      Invalida
        ((match List.rev passos with [] -> 0 | u :: _ -> u.num),
         "há hipóteses não descarregadas no fim da prova")
    else
      match List.rev passos with
      | [] -> Invalida (0, "prova vazia")
      | ultimo :: _ ->
          if ultimo.formula = alvo then Valida (List.length passos)
          else
            Invalida
              (ultimo.num, "a última linha não é a fórmula-alvo")
  with Invalido (n, msg) -> Invalida (n, msg)
