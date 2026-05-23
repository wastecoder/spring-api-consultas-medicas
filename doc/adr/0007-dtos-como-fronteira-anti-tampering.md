# ADR-0007 — DTOs como fronteira contra Web Parameter Tampering

- **Status:** Aceito — 2026-05-21

## Contexto

Expor entidades JPA diretamente nos endpoints é arriscado: o cliente poderia enviar
campos que não deveria controlar (ex.: `id`, `ativo`, `status`, `dataAgendamento`, campos
de auditoria) e a desserialização os aplicaria à entidade — um ataque clássico de **Web
Parameter Tampering**. Também acopla o contrato HTTP ao modelo de persistência: qualquer
mudança na entidade vaza para a API.

## Decisão

Nenhuma entidade é exposta diretamente. Todo endpoint tem **DTOs** como fronteira:

- `dtos/requisicoes/` — DTOs de entrada que contêm **apenas** os campos que o cliente
  pode definir, com Bean Validation (`@NotBlank`, `@Pattern`, `@Size`, `@Min/@Max`,
  `@FutureOrPresent`…). Campos derivados/controlados pelo servidor (id, status inicial,
  data de agendamento, auditoria) **não existem** no DTO de entrada.
- `dtos/respostas/` — DTOs de saída que expõem só o necessário; variantes
  `*RespostaFormatada` para exibição amigável. A auditoria aparece apenas nos endpoints
  de detalhe.
- A conversão DTO ↔ Entity é feita pelos mappers ([ADR-0003](0003-mapeamento-de-dtos-com-mapstruct.md)).

## Alternativas consideradas

- **Expor entidades diretamente.** Menos classes, mas abre o tampering e acopla API ao
  schema.
- **Entidade anotada com `@JsonIgnore`/`@JsonView`.** Reduz a exposição, porém mantém o
  acoplamento e é fácil esquecer de anotar um campo sensível novo.

## Consequências

- ✅ O cliente não consegue setar campos controlados pelo servidor.
- ✅ Contrato HTTP independente do modelo de persistência — a entidade pode evoluir sem
  quebrar a API.
- ✅ Validação declarativa concentrada no DTO de entrada.
- ➖ Mais classes (DTO de requisição + de resposta, às vezes `*RespostaFormatada`) e a
  necessidade de mapeamento entre elas e as entidades.
