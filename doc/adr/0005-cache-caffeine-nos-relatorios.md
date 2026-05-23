# ADR-0005 — Cache Caffeine nos relatórios

- **Status:** Aceito — 2026-05-21

## Contexto

Os relatórios executam consultas pesadas com agregação (`GROUP BY`, somas, contagens)
sobre toda a base de consultas. Vários deles são acessados com frequência por dashboards
e produzem o mesmo resultado por longos períodos — recalculá-los a cada requisição
desperdiça banco e aumenta a latência.

## Decisão

Aplicar **cache in-memory com Caffeine**, via abstração de cache do Spring:

- `@Cacheable` nos métodos de serviço dos relatórios de Consulta, Financeiro, Médico,
  Paciente e Produtividade — apenas nos métodos **sem `id` e sem período arbitrário**
  (alto índice de reaproveitamento).
- `CacheConfig` registra 21 caches nomeados, com **TTL de 60 s** e **máximo de 500
  entradas** somando todos.
- O cache é feito **no service, antes da paginação**, para que páginas diferentes do
  mesmo relatório compartilhem o resultado.
- **Sem `@CacheEvict`**: o TTL de 60 s é o único mecanismo de invalidação — aceita-se
  defasagem de até esse valor.
- A família **Operacional não é cacheada** — seus dados dependem da data corrente.

## Alternativas consideradas

- **Sem cache.** Simples, mas recalcula agregações caras a cada requisição.
- **Redis (cache distribuído).** Necessário se houvesse múltiplas instâncias; excesso de
  infraestrutura para um monólito de instância única. A abstração do Spring permite
  trocar o provedor depois sem mexer nos `@Cacheable`.
- **Invalidação ativa com `@CacheEvict`.** Precisão maior, mas exigiria interceptar toda
  escrita de consulta; a defasagem de 60 s é aceitável para dados gerenciais.

## Consequências

- ✅ Relatórios repetidos respondem da memória; menos carga no banco.
- ✅ Provedor trocável (ex.: Redis) sem alterar os `@Cacheable`.
- ⚠️ Os dados podem estar até 60 s defasados — aceitável para relatórios, não para dados
  transacionais.
- ➖ O cache consome memória da JVM (limitado pelo `tamanho-maximo`).
