# ADR-0002 — Filtros dinâmicos com JPA Specifications

- **Status:** Aceito — 2026-05-21

## Contexto

As listagens de `Medico`, `Paciente`, `Consulta` e `Usuario` aceitam vários filtros
opcionais combináveis (nome, CPF, CRM, especialidade, sexo, status, data, ativo…). A
abordagem original — métodos derivados do Spring Data (`findByNomeContainingAndAtivo`,
`findByCrmSiglaAndCrmDigitos`, …) mais cadeias de `if` no service decidindo qual chamar —
não escalava: cada nova combinação exigia um método novo, e a ordem de prioridade dos
`if` fazia combinações válidas serem silenciosamente ignoradas.

## Decisão

Usar **JPA Specifications**:

- Um pacote `repositories/specifications/` com classes utilitárias
  (`MedicoSpecifications`, `PacienteSpecifications`, `ConsultaSpecifications`,
  `UsuarioSpecifications`), cada uma com métodos estáticos que retornam um
  `Specification<T>` — ou `null` quando o filtro não foi informado.
- Os repositórios estendem `JpaSpecificationExecutor<T>`.
- O service compõe os filtros com `Specification.where(a).and(b).and(c)...`, que ignora
  os `null` automaticamente.

## Alternativas consideradas

- **Métodos derivados + `if`.** Abordagem anterior; explosão combinatória e filtros
  ignorados por prioridade.
- **Criteria API "crua".** Poderosa, mas verbosa e repetitiva para cada filtro.
- **Querydsl.** Tipagem forte agradável, porém adiciona dependência e geração de código
  (classes `Q`) sem ganho relevante para este escopo.

## Consequências

- ✅ Qualquer combinação de filtros funciona, sem método novo de repositório.
- ✅ Filtros pequenos, reutilizáveis e testáveis (`*SpecificationsTest` com `@DataJpaTest`).
- ⚠️ **Mudança de contrato HTTP:** `ativo=null` e `status=null` deixaram de assumir um
  default (`true`/`AGENDADA`) — agora simplesmente não aplicam filtro.
- ➖ Para quem não conhece Specifications, a leitura é menos imediata que um método
  derivado com nome descritivo.
