# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Project

Spring Boot REST API (Java 17, Spring Boot 3.4.5) for managing medical appointments. The Angular front-end lives in a separate repo (`angular-ui-consultas-medicas`). Source comments, identifiers, and commit messages are in **Portuguese** — follow that convention when adding new code.

## Commits

- Não adicionar `Co-Authored-By: Claude ...` (nem qualquer outro trailer indicando coautoria do Claude) nas mensagens de commit. Os commits devem aparecer só com o autor humano.
- **Nunca commitar `CLAUDE.md` nem `progresso.md`** — são arquivos de uso local (orientações para o Claude e roadmap de trabalho) e não devem ir para o repositório remoto. Não fazer `git add` desses arquivos sob nenhuma hipótese.

## Common commands

Use the wrapper (`mvnw.cmd` on Windows PowerShell, `./mvnw` on bash):

- Run the API (dev profile, PostgreSQL): `./mvnw spring-boot:run`
- Build a jar: `./mvnw clean package`
- Run all tests: `./mvnw test`
- Run a single test class: `./mvnw test -Dtest=MedicoServiceImplTest`
- Run a single test method: `./mvnw test -Dtest=MedicoServiceImplTest#nomeDoMetodo`
- Run with a specific profile: `./mvnw spring-boot:run -Dspring-boot.run.profiles=docker`

Tests automatically activate the `test` profile (H2 in-memory) via `@ActiveProfiles("test")`; production code defaults to `dev` (PostgreSQL on `localhost:5432/consultas_medicas`, user `postgres` / `1234` — see `application-dev.yml`).

Swagger UI is served at `/swagger-ui.html` once the app is running.

## Profiles & configuration

- `application.yml` — selects the active profile (`spring.profiles.active`) and toggles the seed-data populator (`popular.banco`).
- `application-dev.yml` — PostgreSQL, `ddl-auto: update`.
- `application-docker.yml` — reads DB connection from env vars for containerized deploys.
- `src/test/resources/application-test.yml` — H2 in-memory, `ddl-auto: create-drop`.

`PopularBancoComDados` (in `configs/`) seeds Médicos, Pacientes and Consultas at startup when tables are empty and `popular.banco=true`. It deliberately inactivates half of each group and only schedules consultas in business hours / weekdays without overlap. A default `admin` user (`admin` / `123456`) is also created by `SecurityConfig#criarUsuarioInicial`.

## Architecture

Single Maven module under `com.consultas.api_consultas`. Layers:

- `controllers/` — REST endpoints. Each report family has its own controller (`RelatorioMedicoController`, `RelatorioFinanceiroController`, etc.).
- `services/` — service **interfaces** at this level. Controllers depend only on the interfaces (low coupling).
  - `services/implementations/` — the `*ServiceImpl` classes.
  - `services/rules/` — extracted business-rule helpers (`ConsultaRules`, `MedicoRules`, `PacienteRules`, `UsuarioRules`) holding validation/derivation logic that would otherwise bloat the service. Add new rule classes here when service logic grows beyond CRUD.
- `repositories/` — Spring Data JPA repositories. List-returning queries for entities like Médico are paginated (`Page<T>`).
- `entities/` — JPA model. `Pessoa` is an abstract `@MappedSuperclass`; `Medico` and `Paciente` extend it. `Usuario` is a separate aggregate referenced 1:1 by both. `Consulta` ties a Médico and a Paciente together with status/date/duration.
- `dtos/requisicoes/` and `dtos/respostas/` — request and response DTOs. Some entities also expose a `*RespostaFormatada` variant for human-readable output (kept alongside the raw form to avoid breaking the front-end). DTOs are also the boundary that prevents Web Parameter Tampering.
- `enums/` — `Funcao`, `Especialidade`, `Sexo`, `SiglaCrm`, `StatusConsulta`.
- `handlers/` — `GlobalExceptionHandler` returns a uniform `ErrorResponse` (message + HTTP code + timestamp); `CustomAccessDeniedHandler` covers 403s.
- `security/` — `AuthenticationService`, `JwtService`, `UserAuthenticated` (the `UserDetails` adapter). `UserDetailsServiceImpl` lives under `services/implementations/`.
- `configs/` — `SecurityConfig`, `CorsConfig`, `SwaggerConfig`, `GlobalConfig`, the `DurationAttributeConverter` (maps `java.time.Duration` to JPA), and `PopularBancoComDados`.

## Authentication & authorization

- Stateless JWT (RSA) — keys are loaded from classpath resources `jwt-private.key` / `jwt-public.key`. CSRF disabled.
- Roles: `ADMIN`, `RECEPCIONISTA`, `MEDICO`, `PACIENTE` (`Funcao` enum).
- Authority claim is the `scope` claim on the JWT, with **no `ROLE_` prefix in the token** — `JwtGrantedAuthoritiesConverter` is configured with `setAuthorityPrefix("")` and `setAuthoritiesClaimName("scope")`. Spring still expects the `ROLE_` prefix internally for `hasRole(...)`, so the scope value must already include it (e.g. `ROLE_ADMIN`) when the token is built.
- URL-level rules live in `SecurityConfig#securityFilterChain`; method-level rules use `@PreAuthorize` (enabled via `@EnableMethodSecurity`). When adding a new endpoint, decide whether the role gate belongs at the URL matcher or as `@PreAuthorize` on the controller/service method, and check the existing matchers — `/relatorios/paciente/historico/**` is a notable exception that allows `PACIENTE`.
- Passwords: BCrypt.

## Testing conventions

- Repository tests run against H2 (`@DataJpaTest` style + `@ActiveProfiles("test")`).
- Service tests use Mockito to mock repositories and rule classes.
- Rule classes have their own dedicated test classes under `services/rules/`.
- Controller tests are not yet implemented (see the unchecked item in README) — when adding them, follow the package layout already in place under `src/test/java/.../controllers/`.

## README

The `README.md` (in Portuguese) is the source of truth for feature scope, role permissions, and the full catalog of reports. Consult it before designing changes that touch authorization rules or report endpoints.
