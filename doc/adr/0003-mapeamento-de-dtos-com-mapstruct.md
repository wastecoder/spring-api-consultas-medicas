# ADR-0003 — Mapeamento de DTOs com MapStruct

- **Status:** Aceito — 2026-05-21

## Contexto

A API converte continuamente entre DTOs de requisição/resposta e entidades JPA. O código
original fazia isso à mão: construtores `new XxxResposta(entity)` e blocos de
`set*/get*` espalhados pelos services de atualização. Esse mapeamento manual era
repetitivo, propenso a esquecer um campo e poluía a lógica de negócio.

## Decisão

Adotar **MapStruct** para o mapeamento DTO ↔ Entity das quatro entidades de domínio
(`Medico`, `Paciente`, `Consulta`, `Usuario`):

- Mappers em `mappers/`, anotados com `@Mapper` e `componentModel = spring` (injetáveis
  como bean).
- Cada mapper expõe `paraEntidade`, `aplicarAtualizacao(@MappingTarget)`, `paraResposta`
  e `paraRespostaComAuditoria`.
- Conversões especiais via helpers `@Named` (ex.: `"HH:mm"` → `LocalTime`,
  `Integer` → `Duration`, id → stub de entidade).
- Código gerado em build time pelo annotation processor; `unmappedTargetPolicy = ERROR`
  faz o build falhar se algum campo de destino ficar sem mapeamento.

## Alternativas consideradas

- **Mapeamento manual.** Abordagem anterior; verboso e fácil de esquecer campos.
- **ModelMapper / reflexão em runtime.** Menos boilerplate, mas mapeamento por reflexão
  é mais lento e só falha em runtime — não no build.
- **Construtores/factory methods nos DTOs.** Mantém o acoplamento DTO→Entity e não cobre
  bem o caso de atualização parcial (`@MappingTarget`).

## Consequências

- ✅ Mapeamento centralizado, sem boilerplate; campo novo esquecido quebra o build.
- ✅ Services de atualização recebem o DTO e chamam `aplicarAtualizacao`, sem blocos de
  `set/get`.
- ➖ Acrescenta annotation processor ao build (precisa conviver com o do Lombok via
  `lombok-mapstruct-binding`).
- ➖ Mapeamentos não triviais exigem aprender as anotações do MapStruct (`@Mapping`,
  `@Named`).
