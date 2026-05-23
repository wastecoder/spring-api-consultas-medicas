# Relatórios da Clínica

Catálogo dos relatórios gerenciais: **6 famílias, 33 endpoints**, todos `GET`, com
exportação opcional em CSV/PDF.

## Sumário

1. [Visão geral](#1-visão-geral)
2. [Convenções](#2-convenções)
3. [Exportação CSV/PDF](#3-exportação-csvpdf)
4. [Cache](#4-cache)
5. [Relatórios de Consulta](#5-relatórios-de-consulta)
6. [Relatórios Financeiros](#6-relatórios-financeiros)
7. [Relatórios de Médico](#7-relatórios-de-médico)
8. [Relatórios Operacionais](#8-relatórios-operacionais)
9. [Relatórios de Paciente](#9-relatórios-de-paciente)
10. [Relatórios de Produtividade](#10-relatórios-de-produtividade)

---

## 1. Visão geral

Cada família tem seu próprio controller sob `/relatorios/<familia>`. Todos os endpoints
são `GET` e devolvem JSON paginado (`PageResponse<T>`) ou, com `?formato=csv|pdf`, um
arquivo para download.

| Família | Base path | Endpoints | Acesso |
|---|---|---|---|
| Consulta | `/relatorios/consulta` | 7 | ADMIN, RECEPCIONISTA |
| Financeiro | `/relatorios/financeiro` | 7 | ADMIN, RECEPCIONISTA |
| Médico | `/relatorios/medico` | 5 | ADMIN, RECEPCIONISTA |
| Operacional | `/relatorios/operacional` | 4 | ADMIN, RECEPCIONISTA |
| Paciente | `/relatorios/paciente` | 5 | ADMIN, RECEPCIONISTA (+ PACIENTE no histórico) |
| Produtividade | `/relatorios/produtividade` | 5 | ADMIN, RECEPCIONISTA |

A autorização é por padrão de URL em `SecurityConfig`. A **única exceção** é
`/relatorios/paciente/historico/**`, liberada também ao `PACIENTE` (para ver o próprio
histórico).

---

## 2. Convenções

Parâmetros de query comuns a (quase) todos os endpoints:

| Parâmetro | Default | Descrição |
|---|---|---|
| `pagina` | `0` | Página (base 0), `@Min(0)` |
| `tamanho` | `5` | Itens por página, `@Min(1)` |
| `formato` | `JSON` | `JSON`, `CSV` ou `PDF` |

- Relatórios de **lista** são paginados com `PageResponse.fromList(...)` (paginação em
  memória, já que muitas consultas usam `GROUP BY`).
- Relatórios de **objeto único** (ex.: faturamento por período, taxa de comparecimento)
  devolvem o objeto direto, sem paginação.
- Endpoints com `{id}` retornam `404` se a entidade não existir; parâmetros inválidos
  retornam `400`. O corpo de erro segue o `ErrorResponse` padrão — ver
  [DOCUMENTATION.md §2](DOCUMENTATION.md#2-erros-http).

---

## 3. Exportação CSV/PDF

Qualquer endpoint aceita `?formato=csv` ou `?formato=pdf` e devolve um arquivo:

- **CSV** — gerado com Apache Commons CSV, separador `;` e BOM UTF-8 (abre corretamente
  no Excel pt-BR).
- **PDF** — gerado com OpenPDF, com cabeçalho, título, parâmetros do relatório e rodapé
  "Página X de Y".

A exportação **ignora a paginação** (gera o conjunto completo). O `RelatorioExportService`
é genérico: serializa via reflection sobre os campos do DTO; relatórios de objeto único
viram uma tabela chave→valor. Veja
[ADR-0006](adr/0006-exportacao-generica-via-reflection.md).

---

## 4. Cache

Os relatórios mais pesados usam **cache Caffeine** in-memory (`@Cacheable` no service,
antes da paginação). São **21 caches pré-registrados** em `CacheConfig`, cobrindo as
famílias Consulta, Financeiro, Médico, Paciente e Produtividade.

- **TTL:** 60 s (`app.cache.ttl-segundos`) — é o único mecanismo de invalidação (não há
  `@CacheEvict`); aceita-se defasagem de até esse valor.
- **Tamanho máximo:** 500 entradas somando todos os caches.
- A família **Operacional não é cacheada** — seus dados dependem da data corrente
  ("hoje", "próximos 7 dias") e mudam o tempo todo.

Detalhes da decisão em [ADR-0005](adr/0005-cache-caffeine-nos-relatorios.md).

---

## 5. Relatórios de Consulta

Base: `/relatorios/consulta`

| Endpoint | Descrição | Parâmetros |
|---|---|---|
| `GET /consultas-por-status` | Quantidade de consultas por status (AGENDADA/CANCELADA/REALIZADA) | `formato` |
| `GET /por-mes` | Consultas agrupadas por mês (todos os anos) | paginação, `formato` |
| `GET /por-ano` | Consultas agrupadas por ano | paginação, `formato` |
| `GET /por-especialidade` | Consultas agrupadas por especialidade médica | paginação, `formato` |
| `GET /por-paciente/{id}` | Todas as consultas de um paciente | `id`, paginação, `formato` |
| `GET /por-medico/{id}` | Todas as consultas de um médico | `id`, paginação, `formato` |
| `GET /por-periodo` | Consultas dentro de um intervalo de datas | `inicio`, `fim`, paginação, `formato` |

---

## 6. Relatórios Financeiros

Base: `/relatorios/financeiro`

| Endpoint | Descrição | Parâmetros |
|---|---|---|
| `GET /faturamento-mensal` | Valor faturado por mês (consultas realizadas) | paginação, `formato` |
| `GET /faturamento-por-medico` | Valor faturado por médico | paginação, `formato` |
| `GET /faturamento-por-especialidade` | Valor faturado por especialidade | paginação, `formato` |
| `GET /faturamento-por-periodo` | Valor faturado num intervalo (objeto único) | `inicio`, `fim`, `formato` |
| `GET /perdas-com-cancelamentos` | Valor total perdido com cancelamentos (objeto único) | `formato` |
| `GET /perda-mensal-com-cancelamentos` | Valor perdido por cancelamento, por ano/mês | paginação, `formato` |
| `GET /perda-por-periodo` | Valor perdido com cancelamentos num intervalo (objeto único) | `inicio`, `fim`, `formato` |

---

## 7. Relatórios de Médico

Base: `/relatorios/medico`

| Endpoint | Descrição | Parâmetros |
|---|---|---|
| `GET /consultas-realizadas` | Quantidade de consultas realizadas por médico | paginação, `formato` |
| `GET /mais-consultas-no-mes` | Médicos com mais consultas num mês/ano | `mes` (1–12), `ano` (≥2000), paginação, `formato` |
| `GET /por-especialidade` | Quantidade de médicos por especialidade | paginação, `formato` |
| `GET /taxa-cancelamento` | Taxa de cancelamento (%) por médico | paginação, `formato` |
| `GET /faturamento` | Valor faturado por médico (consultas realizadas) | paginação, `formato` |

---

## 8. Relatórios Operacionais

Base: `/relatorios/operacional` — relatórios do dia a dia, **sem cache** (dependem da
data atual).

| Endpoint | Descrição | Parâmetros |
|---|---|---|
| `GET /consultas-por-data` | Consultas de uma data (padrão: hoje) | `data` (opcional), paginação, `formato` |
| `GET /consultas-proximos-7-dias` | Consultas dos próximos 7 dias | paginação, `formato` |
| `GET /consultas-pendentes` | Consultas em datas passadas ainda não realizadas | paginação, `formato` |
| `GET /medicos-sem-agendamento` | Médicos sem consultas no mês (padrão: mês atual) | `mes` (1–12, opcional), `ano` (≥2000, opcional), paginação, `formato` |

---

## 9. Relatórios de Paciente

Base: `/relatorios/paciente`

| Endpoint | Descrição | Parâmetros |
|---|---|---|
| `GET /historico/{id}` | Histórico completo de consultas de um paciente | `id`, paginação, `formato` |
| `GET /cancelamentos` | Quantidade de cancelamentos por paciente | paginação, `formato` |
| `GET /mais-consultas` | Pacientes com mais consultas num intervalo | `inicio`, `fim`, paginação, `formato` |
| `GET /distribuicao-sexo` | Quantidade de pacientes por sexo | paginação, `formato` |
| `GET /distribuicao-faixa-etaria` | Quantidade de pacientes por faixa etária | paginação, `formato` |

> `GET /historico/{id}` é o único endpoint de relatório acessível ao papel `PACIENTE`
> (para o próprio histórico), além de ADMIN e RECEPCIONISTA.

---

## 10. Relatórios de Produtividade

Base: `/relatorios/produtividade`

| Endpoint | Descrição | Parâmetros |
|---|---|---|
| `GET /consultas-por-mes` | Consultas por mês, filtradas por status | `status` (padrão `REALIZADA`), paginação, `formato` |
| `GET /media-consultas` | Média de consultas por dia, semana e mês (objeto único) | `formato` |
| `GET /tempo-medio-duracao` | Tempo médio de duração das consultas, em minutos (objeto único) | `formato` |
| `GET /tempo-medio-espera` | Tempo médio entre agendamento e atendimento, em dias (objeto único) | `formato` |
| `GET /taxa-comparecimento` | Taxa de comparecimento = realizadas ÷ agendadas (objeto único) | `formato` |
