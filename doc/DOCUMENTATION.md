# Documentação da API — Recursos de domínio

Referência dos endpoints REST de domínio: **usuários, médicos, pacientes e consultas**.

- Autenticação e endpoints `/auth/*` → [SECURITY.md](SECURITY.md).
- Relatórios (`/relatorios/*`) → [RELATORIOS.md](RELATORIOS.md).
- O contrato vivo e interativo está no **Swagger UI** (`/swagger-ui.html`).

## Sumário

1. [Visão geral & convenções](#1-visão-geral--convenções)
2. [Erros HTTP](#2-erros-http)
3. [Usuários](#3-usuários)
4. [Médicos](#4-médicos)
5. [Pacientes](#5-pacientes)
6. [Consultas](#6-consultas)
7. [Swagger / OpenAPI](#7-swagger--openapi)

---

## 1. Visão geral & convenções

- **Base URL (local):** `http://localhost:8080`
- **Formato:** JSON (`application/json`) em requisições e respostas.
- **Autenticação:** todos os endpoints abaixo exigem o header
  `Authorization: Bearer <access_token>`. Veja [SECURITY.md](SECURITY.md).
- **Datas:** `LocalDate` no formato `yyyy-MM-dd`; horário de consulta no formato `HH:mm`.

### Paginação

Toda listagem aceita os parâmetros de query:

| Parâmetro | Default | Descrição |
|---|---|---|
| `pagina` | `0` | Índice da página (base 0), `@Min(0)` |
| `tamanho` | `5` | Itens por página, `@Min(1)` |
| `ordenarPor` | `nome` (`dataAtendimento` em consultas; `username` em usuários) | Campo de ordenação |
| `direcao` | `asc` | `asc` ou `desc` |

A resposta é um envelope `PageResponse<T>`:

```json
{
  "content": [ /* ... */ ],
  "page": 0,
  "size": 5,
  "totalElements": 42,
  "totalPages": 9,
  "first": true,
  "last": false,
  "hasNext": true,
  "hasPrevious": false
}
```

### Auditoria

Os endpoints de detalhe (`GET /{id}`) incluem um sub-objeto `auditoria`; as listagens
não o incluem (`@JsonInclude(NON_NULL)`):

```json
"auditoria": {
  "createdBy": "admin",
  "createdDate": "2026-05-21T13:40:11Z",
  "lastModifiedBy": "admin",
  "lastModifiedDate": "2026-05-21T13:40:11Z"
}
```

---

## 2. Erros HTTP

Erros são tratados de forma central por `GlobalExceptionHandler` e devolvem sempre o
mesmo corpo `ErrorResponse`:

```json
{
  "message": "dataAtendimento: Data de atendimento é obrigatória",
  "httpStatus": "BAD_REQUEST",
  "timestamp": "2026-05-21T13:40:11-03:00"
}
```

| Status | Quando ocorre |
|---|---|
| `400 Bad Request` | Validação de DTO (`@Valid`), parâmetro inválido (`@Min`/`@Max`/`@Pattern`), regra de negócio (`BusinessRuleException`), tipo/enum incompatível, argumento ilegal |
| `401 Unauthorized` | Sem token, token inválido/expirado, credenciais ou refresh token inválidos, usuário inativo |
| `403 Forbidden` | Autenticado, mas sem permissão para o recurso (papel ou dono dos dados) |
| `404 Not Found` | Entidade não encontrada (`EntityNotFoundException`) |
| `409 Conflict` | Violação de dado único (CRM, CPF, e-mail, username duplicados) |
| `429 Too Many Requests` | Rate limit excedido (`/auth/*`) — ver [SECURITY.md](SECURITY.md) |
| `500 Internal Server Error` | Erro inesperado não tratado |

---

## 3. Usuários

Gestão das contas de acesso (`Usuario`). Um usuário tem `funcao` (`ADMIN`,
`RECEPCIONISTA`, `MEDICO`, `PACIENTE`) e pode ser associado a um médico/paciente.

| Método | Caminho | Descrição | Papéis |
|---|---|---|---|
| `POST` | `/usuarios` | Criar usuário e associar a médico/paciente | ADMIN, RECEPCIONISTA |
| `GET` | `/usuarios` | Listar (filtros: `username`, `funcao`, `ativo`) | ADMIN, RECEPCIONISTA |
| `GET` | `/usuarios/{id}` | Buscar por ID | ADMIN, RECEPCIONISTA |
| `PUT` | `/usuarios/{id}` | Editar dados | ADMIN |
| `DELETE` | `/usuarios/{id}` | Excluir | ADMIN |
| `PATCH` | `/usuarios/inativar/{id}` | Inativar | ADMIN, RECEPCIONISTA |
| `PATCH` | `/usuarios/ativar/{id}` | Ativar | ADMIN, RECEPCIONISTA |

**`UsuarioCadastroDto`** (criação):

| Campo | Tipo | Validação |
|---|---|---|
| `username` | string | obrigatório, 5–30 caracteres, único |
| `email` | string | obrigatório, e-mail válido, ≤ 100 caracteres, único |
| `senha` | string | obrigatória, 5–100 caracteres (armazenada com BCrypt) |
| `funcao` | enum | obrigatória — `ADMIN`/`RECEPCIONISTA`/`MEDICO`/`PACIENTE` |
| `idAssociado` | long | opcional — ID do médico/paciente a vincular |

**`UsuarioAtualizacaoDto`** (edição): `username`, `email` e `senha` (esta opcional —
omita para não alterar).

```http
POST /usuarios
Authorization: Bearer <token>
Content-Type: application/json

{
  "username": "recep.maria",
  "email": "maria@clinica.local",
  "senha": "senha123",
  "funcao": "RECEPCIONISTA"
}
```

```json
// 201 Created
{
  "id": 7,
  "username": "recep.maria",
  "email": "maria@clinica.local",
  "funcao": "RECEPCIONISTA",
  "ativo": true
}
```

---

## 4. Médicos

| Método | Caminho | Descrição | Papéis |
|---|---|---|---|
| `POST` | `/medicos` | Cadastrar médico | ADMIN, RECEPCIONISTA |
| `GET` | `/medicos` | Listar (filtros: `nome`, `crmSigla`, `crmDigitos`, `especialidade`, `ativo`) | ADMIN, RECEPCIONISTA, PACIENTE |
| `GET` | `/medicos/meu-perfil` | Perfil do médico autenticado | MEDICO |
| `GET` | `/medicos/{id}` | Buscar por ID | ADMIN, RECEPCIONISTA, MEDICO |
| `PUT` | `/medicos/{id}` | Editar dados | ADMIN |
| `DELETE` | `/medicos/{id}` | Excluir (só se inativo) | ADMIN |
| `PATCH` | `/medicos/inativar/{id}` | Inativar | ADMIN, RECEPCIONISTA |
| `PATCH` | `/medicos/ativar/{id}` | Ativar | ADMIN, RECEPCIONISTA |

> Em `GET /medicos/{id}`, o `MEDICO` só acessa o próprio cadastro (caso contrário, `403`).
> A exclusão exige que o médico esteja inativo e sem consultas futuras.

**`MedicoRequisicao`** (criação e edição):

| Campo | Tipo | Validação |
|---|---|---|
| `nome` | string | obrigatório, 3–100 caracteres |
| `email` | string | obrigatório, e-mail válido, 5–50 caracteres, único |
| `crmSigla` | enum | obrigatória — UF do CRM (`SP`, `RJ`, `MG`, …) |
| `crmDigitos` | string | obrigatórios, exatamente 6 dígitos numéricos |
| `especialidade` | enum | obrigatória — `CARDIOLOGIA`, `PEDIATRIA`, … |
| `telefone` | string | obrigatório, 10–11 dígitos numéricos |

```http
POST /medicos
Authorization: Bearer <token>
Content-Type: application/json

{
  "nome": "Dra. Ana Souza",
  "email": "ana.souza@clinica.local",
  "crmSigla": "SP",
  "crmDigitos": "123456",
  "especialidade": "CARDIOLOGIA",
  "telefone": "11988887777"
}
```

```json
// 201 Created
{
  "id": 12,
  "nome": "Dra. Ana Souza",
  "email": "ana.souza@clinica.local",
  "crmSigla": "SP",
  "crmDigitos": "123456",
  "especialidade": "CARDIOLOGIA",
  "telefone": "11988887777",
  "ativo": true
}
```

Status possíveis: `201` (criado), `400` (dados inválidos), `404` (não encontrado),
`409` (CRM ou e-mail já cadastrados).

---

## 5. Pacientes

| Método | Caminho | Descrição | Papéis |
|---|---|---|---|
| `POST` | `/pacientes` | Cadastrar paciente | ADMIN, RECEPCIONISTA |
| `GET` | `/pacientes` | Listar (filtros: `nome`, `cpf`, `sexo`, `ativo`) | ADMIN, RECEPCIONISTA, MEDICO |
| `GET` | `/pacientes/meu-perfil` | Perfil do paciente autenticado | PACIENTE |
| `GET` | `/pacientes/{id}` | Buscar por ID | ADMIN, RECEPCIONISTA, PACIENTE |
| `PUT` | `/pacientes/{id}` | Editar dados | ADMIN, RECEPCIONISTA, PACIENTE |
| `DELETE` | `/pacientes/{id}` | Excluir (só se inativo) | ADMIN |
| `PATCH` | `/pacientes/inativar/{id}` | Inativar | ADMIN, RECEPCIONISTA |
| `PATCH` | `/pacientes/ativar/{id}` | Ativar | ADMIN, RECEPCIONISTA |

> Um paciente pode se cadastrar sozinho via `POST /auth/signup` (cadastro self-service) —
> ver [SECURITY.md](SECURITY.md).

**`PacienteRequisicao`** (criação e edição):

| Campo | Tipo | Validação |
|---|---|---|
| `nome` | string | obrigatório, 3–100 caracteres |
| `email` | string | obrigatório, e-mail válido, 5–50 caracteres, único |
| `cpf` | string | obrigatório, exatamente 11 dígitos numéricos, único |
| `sexo` | enum | obrigatório — `MASCULINO`, `FEMININO`, `OUTRO` |
| `dataNascimento` | date | obrigatória, formato `yyyy-MM-dd` |
| `telefone` | string | obrigatório, 10–11 dígitos numéricos |

```http
POST /pacientes
Authorization: Bearer <token>
Content-Type: application/json

{
  "nome": "João Pereira",
  "email": "joao.pereira@email.com",
  "cpf": "12345678901",
  "sexo": "MASCULINO",
  "dataNascimento": "1990-07-15",
  "telefone": "11977776666"
}
```

```json
// 201 Created
{
  "id": 30,
  "nome": "João Pereira",
  "email": "joao.pereira@email.com",
  "cpf": "12345678901",
  "sexo": "MASCULINO",
  "dataNascimento": "1990-07-15",
  "telefone": "11977776666",
  "ativo": true
}
```

Status possíveis: `201`, `400`, `404`, `409` (CPF ou e-mail já cadastrados).

---

## 6. Consultas

| Método | Caminho | Descrição | Papéis |
|---|---|---|---|
| `POST` | `/consultas` | Cadastrar consulta | ADMIN, RECEPCIONISTA, MEDICO, PACIENTE |
| `GET` | `/consultas` | Listar (filtros: `dataAtendimento`, `medicoId`, `pacienteId`, `status`) | ADMIN, RECEPCIONISTA, MEDICO, PACIENTE |
| `GET` | `/consultas/{id}` | Buscar por ID | ADMIN, RECEPCIONISTA, MEDICO, PACIENTE |
| `PUT` | `/consultas/{id}` | Editar dados | ADMIN, RECEPCIONISTA |
| `PATCH` | `/consultas/{id}/realizar` | Marcar como realizada | ADMIN, RECEPCIONISTA, MEDICO |
| `DELETE` | `/consultas/{id}` | Excluir | ADMIN, RECEPCIONISTA |

> Para `MEDICO` e `PACIENTE`, a listagem é automaticamente restringida às próprias
> consultas. O agendamento valida 9 regras de negócio (médico/paciente ativos, sem
> conflito de horário, dia útil, 08:00–18:00, transições de status) — ver
> [ARCHITECTURE.md §6.1](ARCHITECTURE.md#61-agendamento-de-consulta).

**`ConsultaCadastroDto`** (criação):

| Campo | Tipo | Validação |
|---|---|---|
| `dataAtendimento` | date | obrigatória, presente ou futura, `yyyy-MM-dd` |
| `horarioAtendimento` | string | obrigatório, formato `HH:mm` (`00:00`–`23:59`) |
| `duracaoEmMinutos` | int | obrigatória, 1–480 (máx. 8 h) |
| `preco` | decimal | obrigatório, ≥ 0 |
| `motivo` | string | obrigatório, ≤ 200 caracteres |
| `medicoId` | long | obrigatório, > 0 |
| `pacienteId` | long | obrigatório, > 0 |

**`ConsultaAtualizacaoDto`** (edição): mesmos campos do cadastro **mais** `status`
(`AGENDADA`/`CANCELADA`/`REALIZADA`). O status inicial de uma consulta criada é sempre
`AGENDADA`.

```http
POST /consultas
Authorization: Bearer <token>
Content-Type: application/json

{
  "dataAtendimento": "2026-06-01",
  "horarioAtendimento": "09:30",
  "duracaoEmMinutos": 30,
  "preco": 250.00,
  "motivo": "Consulta de rotina",
  "medicoId": 12,
  "pacienteId": 30
}
```

```json
// 201 Created
{
  "id": 101,
  "dataAtendimento": "2026-06-01",
  "horarioAtendimento": "09:30",
  "duracaoEmMinutos": 30,
  "dataAgendamento": "2026-05-21T13:40:11",
  "preco": 250.00,
  "motivo": "Consulta de rotina",
  "status": "AGENDADA",
  "medico": { "id": 12, "nome": "Dra. Ana Souza" },
  "paciente": { "id": 30, "nome": "João Pereira" }
}
```

Status possíveis: `201` (criado), `400` (dados inválidos ou regra de negócio violada,
ex.: conflito de horário), `404` (médico/paciente/consulta não encontrados).

---

## 7. Swagger / OpenAPI

A API expõe documentação OpenAPI 3 interativa:

| Recurso | URL |
|---|---|
| Swagger UI | `http://localhost:8080/swagger-ui.html` |
| OpenAPI JSON | `http://localhost:8080/v3/api-docs` |

Configuração em `SwaggerConfig` (título "API de Agendamentos Médicos", v1.0.0,
autenticação **Bearer JWT**). Cada controller tem `@Tag`; cada endpoint tem `@Operation`
e `@ApiResponse`. Para testar endpoints protegidos no Swagger UI, clique em
**Authorize** e cole apenas o token (sem o prefixo `Bearer `).
