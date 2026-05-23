# Desenvolvimento

Como subir, configurar, testar e empacotar a API localmente.

## Sumário

1. [Pré-requisitos](#1-pré-requisitos)
2. [Configuração inicial](#2-configuração-inicial)
3. [Subir o ambiente](#3-subir-o-ambiente)
4. [Comandos úteis](#4-comandos-úteis)
5. [Profiles & configuração](#5-profiles--configuração)
6. [Variáveis de ambiente](#6-variáveis-de-ambiente)
7. [Banco de dados e migrations](#7-banco-de-dados-e-migrations)
8. [Seed de dados](#8-seed-de-dados)
9. [Chaves JWT](#9-chaves-jwt)
10. [Docker](#10-docker)
11. [CI/CD](#11-cicd)
12. [Troubleshooting](#12-troubleshooting)
13. [Onde achar as coisas no código](#13-onde-achar-as-coisas-no-código)

---

## 1. Pré-requisitos

| Ferramenta | Versão | Para quê |
|---|---|---|
| JDK | 17 | Compilar e rodar a API |
| Maven Wrapper | incluso (`mvnw`) | Build — não precisa instalar Maven |
| Docker Desktop | recente | PostgreSQL e/ou stack completa |
| IDE | IntelliJ IDEA (sugerido) | Rodar a API fora do container |

> Os comandos abaixo usam `mvnw.cmd` no PowerShell (Windows) e `./mvnw` no bash.

---

## 2. Configuração inicial

Feito **uma vez** após clonar o repositório:

```powershell
Copy-Item .env.example .env
```

Os defaults do `.env` já funcionam para desenvolvimento local. As chaves RSA do JWT já
vêm versionadas em `keys/` para uso local (em produção, use chaves próprias — ver
[seção 9](#9-chaves-jwt)). O `.env` é carregado automaticamente pelo `spring-dotenv`, sem
precisar exportar variáveis no shell.

---

## 3. Subir o ambiente

### Opção A — IDE + PostgreSQL no Docker (dia a dia)

```powershell
docker compose up -d postgres          # sobe só o banco
```

Rode a classe `ApiDeConsultasMedicasApplication` na IDE — o perfil `dev` é o default. A
API sobe em `http://localhost:8080`. Para parar o banco: `docker compose stop postgres`.

### Opção B — Tudo no Docker

```powershell
docker compose up --build
```

Sobe `postgres` (5432), `app` (8080) e `prometheus` (9090). Para parar:
`docker compose down` (adicione `-v` para apagar o volume do banco).

### Acessos úteis

| Recurso | URL |
|---|---|
| Swagger UI | `http://localhost:8080/swagger-ui.html` |
| OpenAPI JSON | `http://localhost:8080/v3/api-docs` |
| Health check | `http://localhost:8080/actuator/health` |
| Métricas Prometheus | `http://localhost:8080/actuator/prometheus` |
| Prometheus UI (modo Docker) | `http://localhost:9090` |

Login inicial: usuário `admin` / senha `123456` (configurável via `ADMIN_USERNAME` /
`ADMIN_PASSWORD`).

---

## 4. Comandos úteis

| Comando | O que faz |
|---|---|
| `./mvnw spring-boot:run` | Roda a API no perfil `dev` |
| `./mvnw spring-boot:run -Dspring-boot.run.profiles=docker` | Roda em outro perfil |
| `./mvnw clean package` | Gera o jar em `target/` |
| `./mvnw test` | Roda toda a suíte de testes (perfil `test`, H2) |
| `./mvnw test -Dtest=MedicoServiceImplTest` | Roda uma classe de teste |
| `./mvnw test -Dtest=MedicoServiceImplTest#nomeDoMetodo` | Roda um método de teste |

---

## 5. Profiles & configuração

`application.yml` seleciona o perfil ativo (`spring.profiles.active`) e guarda os
defaults comuns; cada `application-<perfil>.yml` sobrescreve datasource, `ddl-auto` e o
que for específico.

| Perfil | Arquivo | Banco | `ddl-auto` | Flyway | Seed (`popular.banco`) |
|---|---|---|---|---|---|
| `dev` | `application-dev.yml` | PostgreSQL local (`localhost:5432/consultas_medicas`) | `validate` | ✅ | `true` |
| `docker` | `application-docker.yml` | PostgreSQL do compose (env vars) | `validate` | ✅ | `true` |
| `prod` | `application-prod.yml` | PostgreSQL via `DATABASE_URL` | `validate` | ✅ | `false` |
| `test` | `src/test/resources/application-test.yml` | H2 in-memory | `create-drop` | ❌ desabilitado | `false` |

Os testes ativam o perfil `test` automaticamente via `@ActiveProfiles("test")`. Em
`dev`/`docker`/`prod` o schema é criado/versionado pelo **Flyway** e o Hibernate apenas
**valida** (`ddl-auto: validate`).

---

## 6. Variáveis de ambiente

Template completo em [`.env.example`](../.env.example). Resumo:

| Grupo | Variáveis | Observação |
|---|---|---|
| JWT | `JWT_PRIVATE_KEY_PATH`, `JWT_PUBLIC_KEY_PATH` | Prefixo `file:` ou `classpath:` |
| Admin inicial | `ADMIN_USERNAME`, `ADMIN_PASSWORD`, `ADMIN_EMAIL` | Usuário criado no 1º boot |
| Postgres (dev) | `DB_PASSWORD` | Usuário fixo `postgres` |
| Postgres (docker) | `DB_NAME`, `DB_USER`, `DB_PASSWORD` | Lidos pelo container e pela app |
| Produção | `DATABASE_URL`, `SPRING_PROFILES_ACTIVE=prod` | URL JDBC com credenciais |
| E-mail | `APP_FRONTEND_URL`, `APP_PASSWORD_RECOVERY_REMETENTE`, `MAILTRAP_*`, `SPRING_MAIL_*` | Ver [SECURITY.md](SECURITY.md) |

Também são configuráveis em `application.yml` (com defaults): rate limit
(`rate-limit.*`) e cache (`app.cache.ttl-segundos`, `app.cache.tamanho-maximo`).

---

## 7. Banco de dados e migrations

O schema PostgreSQL é versionado com **Flyway**. As migrations ficam em
`src/main/resources/db/migration/` e rodam automaticamente no start (perfis
`dev`/`docker`/`prod`), antes da validação do Hibernate.

| Migration | Cria |
|---|---|
| `V1__cria_tabela_usuario.sql` | `usuario` |
| `V2__cria_tabela_medico.sql` | `medico` |
| `V3__cria_tabela_paciente.sql` | `paciente` |
| `V4__cria_tabela_consulta.sql` | `consulta` |
| `V5__cria_tabela_refresh_token.sql` | `refresh_token` |
| `V6__cria_tabela_token_blacklist.sql` | `token_blacklist` |
| `V7__cria_tabela_password_reset_token.sql` | `password_reset_token` |

**Para alterar o schema:** crie uma nova migration `V<n>__descricao.sql` — nunca edite
uma migration já aplicada. Em `test` o Flyway é desabilitado e o H2 usa o schema gerado
pelo Hibernate (`create-drop`), pois as migrations são específicas do PostgreSQL.

---

## 8. Seed de dados

`PopularBancoComDados` (em `configs/`) popula médicos, pacientes e consultas no start
**quando as tabelas estão vazias** e `popular.banco=true`. Ele inativa metade de cada
grupo e agenda consultas só em horário comercial / dias úteis, sem sobreposição —
gerando um cenário realista. Em `prod`, `popular.banco` é `false`.

Um usuário `admin` é criado em todo boot por `SecurityConfig#criarUsuarioInicial` (se
ainda não existir).

---

## 9. Chaves JWT

A autenticação JWT usa um par de chaves RSA. Os caminhos vêm de
`jwt.private-key-path` / `jwt.public-key-path` (defaults apontam para `keys/` no
projeto). As chaves de `keys/` são para **uso local**; em produção, gere um par próprio e
aponte as variáveis `JWT_*_KEY_PATH` para um local seguro (ex.: secret manager). Os
testes usam chaves separadas em `src/test/resources/keys/`.

---

## 10. Docker

- **`Dockerfile`** — multi-stage: estágio de build (Temurin 17 JDK + Maven Wrapper)
  gera o jar; estágio de runtime (Temurin 17 JRE) só copia o jar. Expõe a porta 8080.
- **`docker-compose.yml`** — três serviços:

  | Serviço | Imagem / origem | Porta | Observação |
  |---|---|---|---|
  | `postgres` | `postgres:16-alpine` | 5432 | Volume `pgdata`, healthcheck `pg_isready` |
  | `app` | build do `Dockerfile` | 8080 | Perfil `docker`, bind-mount `./keys` (ro) |
  | `prometheus` | `prom/prometheus` | 9090 | Faz scrape de `app:8080/actuator/prometheus` |

Comandos: `docker compose up --build` (sobe tudo), `docker compose down -v` (derruba e
apaga o volume do banco).

---

## 11. CI/CD

GitHub Actions em [`.github/workflows/ci.yml`](../.github/workflows/ci.yml), disparado em
`push` e `pull_request` na `main`:

1. **`test`** — JDK 17 com cache Maven, roda `./mvnw -B -ntp test` (H2, perfil `test`).
2. **`docker-build`** — depende de `test`; faz o build da imagem Docker **sem push**.

---

## 12. Troubleshooting

| Sintoma | Causa provável | Resolução |
|---|---|---|
| `Schema-validation: missing table/column` ao subir | Banco com schema antigo ou migration nova não aplicada | `docker compose down -v` e suba o Postgres limpo; o Flyway recria o schema |
| Porta 5432 já em uso | Container Postgres antigo ainda rodando | `docker ps -a` e remova o container; confira `netstat -ano \| Select-String ":5432"` |
| `Flyway ... migration checksum mismatch` | Uma migration já aplicada foi editada | Reverta a edição; mudanças de schema vão em uma **nova** migration |
| `401 Unauthorized` em todos os endpoints | Token ausente/expirado, ou chaves JWT erradas | Refaça o login; confira `JWT_*_KEY_PATH` |
| E-mail de recuperação não chega | `MAILTRAP_*` em branco | Preencha as credenciais do Mailtrap no `.env` — ver [SECURITY.md](SECURITY.md) |
| Seed não roda | Tabelas já têm dados, ou `popular.banco=false` | O seed só roda com tabelas vazias; suba o banco limpo |

---

## 13. Onde achar as coisas no código

| Procurando por... | Vá para |
|---|---|
| Endpoints REST | `controllers/` |
| Regras de negócio | `services/rules/` e `services/implementations/` |
| Configuração de segurança | `configs/SecurityConfig.java` |
| Tratamento de erros | `handlers/GlobalExceptionHandler.java` |
| Filtros de listagem | `repositories/specifications/` |
| Conversão DTO ↔ Entity | `mappers/` |
| Constantes (TTL, limites) | `constants/AppConstants.java` |
| Migrations do banco | `src/main/resources/db/migration/` |
| Seed de dados | `configs/PopularBancoComDados.java` |
