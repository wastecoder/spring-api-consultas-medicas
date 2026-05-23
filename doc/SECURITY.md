# Segurança & Autenticação

JWT, refresh token, revogação, recuperação de senha, rate limiting e controle de acesso
por papel.

## Sumário

1. [Visão geral](#1-visão-geral)
2. [Tokens JWT](#2-tokens-jwt)
3. [Refresh token](#3-refresh-token)
4. [Logout e revogação](#4-logout-e-revogação)
5. [Endpoints de autenticação](#5-endpoints-de-autenticação)
6. [Cadastro self-service](#6-cadastro-self-service)
7. [Recuperação de senha](#7-recuperação-de-senha)
8. [Rate limiting](#8-rate-limiting)
9. [Papéis e autorização](#9-papéis-e-autorização)
10. [Senhas e CORS](#10-senhas-e-cors)

---

## 1. Visão geral

A API é **stateless**: não há sessão de servidor nem cookies, e o CSRF está desabilitado.
Cada requisição protegida carrega um **access token JWT** no header
`Authorization: Bearer <token>`. A segurança é configurada em
[`SecurityConfig`](../src/main/java/com/consultas/api_consultas/configs/SecurityConfig.java),
com Spring Security atuando como **OAuth2 Resource Server**.

```mermaid
flowchart LR
    L["POST /auth/login"] -->|"access + refresh"| C["Cliente"]
    C -->|"Authorization: Bearer"| API["Endpoints protegidos"]
    C -->|"access expirou"| R["POST /auth/refresh"]
    R -->|"novo par"| C
    C -->|"encerrar sessão"| LO["POST /auth/logout"]
```

Detalhes da decisão em [ADR-0004](adr/0004-jwt-rs256-com-refresh-token.md).

---

## 2. Tokens JWT

O **access token** é um JWT assinado com **RSA (RS256)** — chave privada assina, chave
pública valida. As chaves são carregadas dos caminhos `jwt.private-key-path` /
`jwt.public-key-path` (ver [DEVELOPMENT.md §9](DEVELOPMENT.md#9-chaves-jwt)).

**Claims emitidos** (`JwtService`):

| Claim | Conteúdo |
|---|---|
| `iss` | `spring-security-jwt` |
| `jti` (`id`) | UUID único do token — usado para revogação |
| `iat` / `exp` | Emissão e expiração (TTL **3600 s = 1 hora**) |
| `sub` | ID do usuário (identidade estável entre perfis) |
| `username` | Username — vira o `principal` da autenticação |
| `scope` | Lista de papéis, já com prefixo `ROLE_` (ex.: `ROLE_ADMIN`) |

> O `JwtGrantedAuthoritiesConverter` é configurado com `authorityPrefix = ""` e
> `authoritiesClaimName = "scope"`: o prefixo `ROLE_` **já está dentro do token**, de
> modo que `hasRole("ADMIN")` funciona sem o Spring reanexar o prefixo.

O TTL é a constante `AppConstants.JWT_EXPIRACAO_SEGUNDOS`.

---

## 3. Refresh token

O **refresh token** é um valor opaco (UUID) persistido na tabela `refresh_token`, com TTL
de **7 dias** (`AppConstants.JWT_REFRESH_EXPIRACAO_SEGUNDOS = 604800`). Ele serve para
obter um novo access token sem refazer login.

**Rotação:** a cada `POST /auth/refresh`, o refresh usado é **apagado** e um novo par
(access + refresh) é emitido (`RefreshTokenService#validarERotacionar`). Um refresh
expirado é removido do banco; se o usuário estiver inativo, o refresh é revogado e a
operação falha com `401`.

---

## 4. Logout e revogação

Como o access token é stateless, ele não pode ser "apagado" — por isso há uma
**blacklist**:

- `POST /auth/logout` adiciona o `jti` do access token à tabela `token_blacklist` e
  **revoga** (apaga) o refresh token informado.
- O `BlacklistedTokenFilter` roda após o filtro de autenticação Bearer e rejeita
  qualquer requisição cujo `jti` esteja na blacklist.
- O `TokenCleanupScheduler` remove periodicamente entradas expiradas de
  `token_blacklist` e `refresh_token`.

```mermaid
sequenceDiagram
    actor Cliente
    participant AC as AuthController
    participant AS as AuthenticationService
    participant BL as TokenBlacklist
    participant RT as RefreshToken

    Cliente->>AC: POST /auth/logout (Bearer + refreshToken)
    AC->>AS: logout(jwt, refreshToken)
    AS->>BL: blacklistar(jti)
    AS->>RT: revogar(refreshToken)
    AC-->>Cliente: 204 No Content
```

---

## 5. Endpoints de autenticação

Todos sob `/auth`. `login`, `refresh`, `forgot-password`, `reset-password` e `signup`
são **públicos**; `logout` exige autenticação.

| Método | Caminho | Descrição | Acesso |
|---|---|---|---|
| `POST` | `/auth/login` | Autentica e devolve o par de tokens | Público (rate limit) |
| `POST` | `/auth/refresh` | Troca o refresh por um novo par (rotação) | Público |
| `POST` | `/auth/logout` | Revoga refresh + blacklista o access | Autenticado |
| `POST` | `/auth/signup` | Cadastro self-service de paciente + auto-login | Público (rate limit) |
| `POST` | `/auth/forgot-password` | Solicita e-mail de redefinição de senha | Público (rate limit) |
| `POST` | `/auth/reset-password` | Redefine a senha com o token recebido | Público |

### `POST /auth/login`

```http
POST /auth/login
Content-Type: application/json

{ "username": "admin", "senha": "123456" }
```

```json
// 200 OK
{
  "accessToken": "eyJhbGciOiJSUzI1NiJ9...",
  "refreshToken": "5d1c8f2e-9b7a-4c3d-8e1f-0a2b3c4d5e6f",
  "expiresIn": 3600,
  "tokenType": "Bearer"
}
```

Respostas: `200` (sucesso), `401` (credenciais inválidas ou usuário inativo),
`429` (muitas tentativas).

### `POST /auth/refresh`

Body `{ "refreshToken": "..." }` → mesmo `AuthTokenDTO` do login. `401` se o refresh for
inválido, expirado ou pertencer a usuário inativo.

### `POST /auth/logout`

Exige `Authorization: Bearer <access>` e body `{ "refreshToken": "..." }`. Responde
`204 No Content`.

---

## 6. Cadastro self-service

`POST /auth/signup` cria, em uma única chamada pública, um `Usuario` com
`funcao = PACIENTE` **e** o `Paciente` correspondente, devolvendo já um par de tokens
(auto-login).

**`SignupDto`:**

| Campo | Validação |
|---|---|
| `nome` | obrigatório, 3–100 caracteres |
| `cpf` | obrigatório, 11 dígitos numéricos |
| `sexo` | obrigatório — `MASCULINO`/`FEMININO`/`OUTRO` |
| `dataNascimento` | obrigatória, passada ou presente, `yyyy-MM-dd` |
| `telefone` | obrigatório, 10–11 dígitos numéricos |
| `email` | obrigatório, e-mail válido, 5–50 caracteres |
| `username` | obrigatório, 5–30 caracteres |
| `senha` | obrigatória, 5–100 caracteres |

Respostas: `201` (criado + tokens), `400` (dados inválidos), `409` (username, e-mail ou
CPF já cadastrados), `429` (muitas tentativas).

---

## 7. Recuperação de senha

Fluxo self-service de "esqueci minha senha", para qualquer perfil com e-mail cadastrado.

```mermaid
sequenceDiagram
    actor Usuario
    participant API
    participant Mail as SMTP
    Usuario->>API: POST /auth/forgot-password { email }
    API-->>Usuario: 204 (sempre — não revela se o e-mail existe)
    API->>Mail: envia link com token (TTL 15 min)
    Usuario->>API: POST /auth/reset-password { token, novaSenha }
    API->>API: troca senha (BCrypt) + revoga refresh tokens
    API-->>Usuario: 204 No Content
```

- **`POST /auth/forgot-password`** — body `{ "email": "..." }`. Responde **sempre
  `204`** (não revela se o e-mail existe). Havendo um usuário ativo, gera um token opaco
  (UUID) com TTL de **15 minutos** (`PasswordResetToken`) e envia o link de redefinição.
- **`POST /auth/reset-password`** — body `{ "token": "...", "novaSenha": "..." }`. Valida
  o token (existe, não usado, não expirado), troca a senha com BCrypt e **revoga todos os
  refresh tokens** do usuário, encerrando as sessões abertas. Token inválido → `401`.

**Configuração de e-mail:** em dev/docker o SMTP padrão é o sandbox do **Mailtrap**; em
produção, host/credenciais vêm de `SPRING_MAIL_*` (ex.: SendGrid). Variáveis relevantes:
`APP_FRONTEND_URL`, `APP_PASSWORD_RECOVERY_REMETENTE`, `MAILTRAP_*`, `SPRING_MAIL_*` —
ver [DEVELOPMENT.md §6](DEVELOPMENT.md#6-variáveis-de-ambiente).

---

## 8. Rate limiting

Endpoints públicos de autenticação têm limite de tentativas por janela de tempo. Os
valores são configuráveis em `application.yml` (`rate-limit.*`); ao estourar, a API
responde `429 Too Many Requests` com o header `Retry-After`.

| Endpoint | Chave | Default (`dev`) |
|---|---|---|
| `/auth/login` | IP + username | 10 tentativas / 60 s |
| `/auth/forgot-password` | IP + e-mail | 3 / 1 hora |
| `/auth/signup` | IP + e-mail | 5 / 1 hora |

No perfil `test` as capacidades são reduzidas para tornar os testes de `429` rápidos.

---

## 9. Papéis e autorização

Quatro papéis, no enum `Funcao`: **`ADMIN`**, **`RECEPCIONISTA`**, **`MEDICO`**,
**`PACIENTE`**.

A autorização atua em duas camadas:

- **Por URL** — `SecurityConfig#securityFilterChain` define `requestMatchers` por método
  HTTP e caminho.
- **Por método** — `@PreAuthorize` nos controllers (habilitado por `@EnableMethodSecurity`),
  refinando o que a regra de URL libera.
- **Dono dos dados** — `SecurityUtil` (`canAccessDoctor`, `getLoggedPatient`, …) garante
  que `MEDICO`/`PACIENTE` só acessem os próprios registros.

### Matriz de acesso (resumo)

| Área | ADMIN | RECEPCIONISTA | MEDICO | PACIENTE |
|---|:--:|:--:|:--:|:--:|
| Usuários (CRUD) | ✅ | parcial¹ | — | — |
| Médicos — escrita | ✅ | criar/ativar | — | — |
| Médicos — leitura | ✅ | ✅ | próprio | listar |
| Pacientes — escrita | ✅ | ✅ | — | editar próprio |
| Pacientes — leitura | ✅ | ✅ | ✅ | próprio |
| Consultas | ✅ | ✅ | criar/ver/realizar (próprias) | criar/ver (próprias) |
| Relatórios gerais | ✅ | ✅ | — | — |
| Relatório histórico do paciente | ✅ | ✅ | — | próprio² |
| Actuator (`/metrics`, `/info`) | ✅ | — | — | — |

¹ `RECEPCIONISTA` cria/lista/ativa/inativa usuários, mas editar (`PUT`) e excluir
(`DELETE`) são exclusivos do `ADMIN`.
² `/relatorios/paciente/historico/**` é a exceção que libera o `PACIENTE` — ver
[RELATORIOS.md](RELATORIOS.md).

> O detalhamento de papéis por endpoint está em [DOCUMENTATION.md](DOCUMENTATION.md)
> (domínio) e [RELATORIOS.md](RELATORIOS.md) (relatórios).

### Endpoints públicos

Liberados sem autenticação: Swagger (`/swagger-ui/**`, `/v3/api-docs/**`),
`/auth/login`, `/auth/refresh`, `/auth/forgot-password`, `/auth/reset-password`,
`/auth/signup`, `/actuator/health` e `/actuator/prometheus`.

---

## 10. Senhas e CORS

- **Senhas** — sempre armazenadas com **BCrypt** (`PasswordEncoder` em `SecurityConfig`).
  Nunca trafegam nem são persistidas em texto puro.
- **Usuário admin inicial** — criado no primeiro boot por
  `SecurityConfig#criarUsuarioInicial` (`ADMIN_USERNAME`/`ADMIN_PASSWORD`); em produção,
  use valores fortes via variáveis de ambiente.
- **CORS** — `CorsConfig` libera a origem do front-end Angular (`http://localhost:4200`)
  para `GET`, `POST`, `PUT`, `DELETE`, `PATCH`. Ao hospedar o front em outro domínio,
  inclua-o nessa configuração.
