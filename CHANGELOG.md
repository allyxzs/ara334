# Changelog — ARA 334

## 1.0.0 — 2026-12-09

- Lançamento inicial do ARA 334 — Lógica Matemática em OCaml.
- Lógica proposicional: parser (¬ ∧ ∨ → ↔), tabela-verdade, classificação
  (tautologia / contradição / contingente), NNF, CNF e DPLL.
- Lógica de primeira ordem: termos, predicados, quantificadores ∀ ∃,
  unificação de Robinson com occurs-check e resolução.
- Dedução natural: verificação de provas (∧, ∨, →, ¬, ↔, RAA, rep).
- CLI (`demo`, `tabela`, `sat`, `cnf`, `unificar`, `provar`, `serve`) e
  servidor web local com API JSON na porta 3340.
- 112 testes próprios, sem framework externo.
