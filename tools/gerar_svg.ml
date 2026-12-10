(* gerar_svg.ml — gera assets/arvore.svg com o próprio projeto.
   Rode na raiz do projeto: make assets *)
let () =
  let f = Proposicional.parse "(p -> q) -> (~q -> ~p)" in
  let svg = Proposicional.svg_arvore f in
  let oc = open_out "assets/arvore.svg" in
  output_string oc svg;
  close_out oc;
  print_endline "assets/arvore.svg gerado"
