# Progresso do Projeto — API de Consultas Médicas

> Snapshot em **2026-05-08**. Back-end Spring Boot 3.4.5 / Java 17 / PostgreSQL.
> Front-end Angular fica em repositório separado e ainda está em andamento — veja a nota no final.

---

## ✅ O que está pronto

### Domínio e CRUD
- Modelagem com herança: `Pessoa` (`@MappedSuperclass`) → `Medico` e `Paciente`; `Consulta` referenciando ambos; `Usuario` 1:1 com Médico/Paciente.
- 5 controllers de recurso (`Auth`, `Usuario`, `Medico`, `Paciente`, `Consulta`) com CRUD completo, incluindo **soft-delete** via `PATCH /ativar` e `PATCH /inativar` em médico e paciente.
- Filtros de busca em listagens (nome, CPF, sexo, ativo, data de atendimento, médico, paciente, status).
- DTOs separados em `requisicoes/` e `respostas/` — request DTOs evitam **Web Parameter Tampering** e a aplicação tem variantes `*RespostaFormatada` para saída amigável.

### Segurança e autenticação
- JWT **RS256** com chaves carregadas do classpath (`SecurityConfig`, `JwtService`).
- Hash de senha com **BCrypt**.
- `@EnableMethodSecurity` ligado, `@PreAuthorize` aplicado nos controllers de domínio.
- Autorização por papel — **ADMIN**, **RECEPCIONISTA**, **MEDICO**, **PACIENTE** — com regras tanto na URL (`SecurityFilterChain`) quanto a nível de método.
- `CustomAccessDeniedHandler` retornando JSON consistente em 403.
- `CommandLineRunner` cria o usuário **admin** padrão na primeira execução.
- CORS liberado para `http://localhost:4200` (Angular).

### Relatórios
- 6 controllers (`/relatorios/consulta`, `/financeiro`, `/medico`, `/operacional`, `/paciente`, `/produtividade`) totalizando **~31 endpoints** funcionais — nenhum placeholder.
- 31 DTOs de resposta organizados em `dtos/respostas/relatorios/` por categoria.
- `/relatorios/paciente/historico/{id}` corretamente liberado para o próprio **PACIENTE**.

### Validação e regras de negócio
- Bean Validation (`@NotBlank`, `@Email`, `@Pattern`, `@FutureOrPresent`, `@Min`/`@Max`) nos principais DTOs de cadastro.
- Regras de negócio extraídas em `services/rules/`:
  - `ConsultaRules`: 6 regras (médico/paciente ativos, sem sobreposição, dias úteis, horário comercial 08–18h, transição válida de status, bloqueio de cancelar consulta já realizada).
  - `MedicoRules` / `PacienteRules`: bloqueio de inativação quando há consultas futuras.
  - `UsuarioRules`: username único, regras de associação Usuário ↔ Médico/Paciente.

### Tratamento de erros
- `GlobalExceptionHandler` com cobertura para ~10 exceções (`MethodArgumentNotValidException`, `EntityNotFoundException`, `BusinessRuleException`, `DataIntegrityViolationException`, `BadCredentialsException`, `AccessDeniedException`, etc.).
- `ErrorResponse` uniforme com mensagem, status HTTP e timestamp.

### Banco de dados e perfis
- Perfis prontos: `dev` (Postgres), `docker` (env vars), `test` (H2 in-memory).
- Seed via `PopularBancoComDados`: ~20 médicos, ~20 pacientes, ~40 consultas, com metade inativada e mix de status (`AGENDADA`/`REALIZADA`/`CANCELADA`). Toggle por `popular.banco`.
- `DurationAttributeConverter` para mapear `java.time.Duration` no JPA.
- `Clock` injetável (`GlobalConfig`) — facilita teste de regras temporais.

### Documentação
- Swagger UI em `/swagger-ui.html` com Bearer Token configurado em `SwaggerConfig`.
- `@Tag` por controller e `@Operation` na maioria dos endpoints.

### Testes
- **~164 testes** unitários distribuídos em 11 classes:
  - Repositórios: `Consulta`, `Medico`, `Paciente`.
  - Services impl: `Consulta`, `Medico`, `Paciente`, `Usuario`.
  - Rules: `Consulta`, `Medico`, `Paciente`.
- Perfil `test` ativado automaticamente via `@ActiveProfiles("test")`.

---

## 🛠️ O que pode ser melhorado (do que já existe)

### Segurança — crítico
- **Segredos no repositório**: `jwt-private.key` e `jwt-public.key` em `src/main/resources/`, senha `1234` em `application-dev.yml`, admin default `admin/123456` em `SecurityConfig`. Mover para variáveis de ambiente, regenerar as chaves e limpar o histórico do Git.
- **Sem rate limit** em `/auth/login` — força bruta livre.

### Paginação e performance
- ~~Apenas `MedicoController` retorna `PageResponse`. `PacienteController#listarTodosPacientes`, `ConsultaController#listarTodasConsultas`, `UsuarioController#listarUsuarios` e **todos** os relatórios devolvem `List` inteira → risco de OOM com volume de produção.~~ ✅
- ~~Padronizar uma classe de constantes para tamanho/página default em vez de `defaultValue = "5"` espalhado.~~ ✅ (`AppConstants.PAGINACAO_PAGINA_DEFAULT` / `PAGINACAO_TAMANHO_DEFAULT`)

### Cobertura de testes
- ~~Pasta `src/test/java/.../controllers/` **vazia** — item já marcado como `[ ]` no README.~~ ✅ (10 `*ControllerTest` em `@WebMvcTest` + `TestSecurityConfig` espelhando a matriz de roles)
- ~~Os 6 `Relatorio*ServiceImpl` não têm teste algum.~~ ✅ (6 testes Mockito + 1 `@DataJpaTest` no Financeiro para validar JPQL agregado)
- ~~`UserDetailsServiceImpl` sem teste.~~ ✅
- ~~Sem testes de integração `@SpringBootTest` + `MockMvc` validando o fluxo completo (login → criar consulta → buscar).~~ ✅ (`FluxoConsultaIntegrationTest`)

### JWT e autenticação
- ~~Expiração fixa em `3600L` segundos como magic number em `JwtService` — externalizar.~~ ✅ (`AppConstants.JWT_EXPIRACAO_SEGUNDOS`)
- ~~Sem **refresh token**, sem endpoint de **logout**, sem blacklist/revogação.~~ ✅ (refresh opaco rotativo + `/auth/logout` com blacklist via `jti`)

### Autorização
- ~~`UsuarioController` está protegido apenas pelo fallback `anyRequest().hasAnyRole("ADMIN", "RECEPCIONISTA")` do `SecurityConfig`. Vale formalizar com `@PreAuthorize` no controller para deixar a intenção explícita e evitar regressão silenciosa se o fallback mudar.~~ ✅

### Tratamento de exceções
- Faltam handlers para `ConstraintViolationException` (validação em `@PathVariable`/`@RequestParam` cai fora do `MethodArgumentNotValidException`) e para `TransactionSystemException`.

### Validação de DTOs
- `ConsultaAtualizacaoDto` sem `@FutureOrPresent` — permite atualizar consulta para data passada.
- `LoginDTO` poderia ter `@Size`/`@Pattern` para username/senha.

### Documentação Swagger
- ~~Controllers de relatório têm `@Operation`, mas a maioria está sem `@ApiResponse(responseCode = "200" / "400" / "404")` — documentação irregular comparada aos controllers de domínio.~~ ✅

### Limpeza de código
- Linhas comentadas em `MedicoServiceImpl.java:111` e `PacienteServiceImpl.java:104` (`setAtivo(getAtivo())` "Não altera o ativo ao editar").
- Comentário ambíguo `// TODOS: Swagger` em `SecurityConfig.java:51`.
- ~~Magic numbers espalhados: `3600` (`JwtService`), `480` (`ConsultaCadastroDto`), `1440` (`RelatorioProdutividadeServiceImpl`), datas-âncora `LocalDate.of(2000, 1, 1)` e `now().plusYears(5)` em `RelatorioFinanceiroServiceImpl`. Centralizar numa classe `AppConstants`.~~ ✅ (todos em `AppConstants`)

---

## 🚀 O que pode ser adicionado futuramente

### Infraestrutura e deploy
- **`Dockerfile`** + **`docker-compose.yml`** na raiz (já existe `application-docker.yml`, falta o container em si).
- **`application-prod.yml`** para deploy (Railway é citado no README, mas o arquivo não existe).
- **CI/CD** — não há `.github/workflows/` nem `.gitlab-ci.yml`. Pipeline mínima rodando `mvn test` + build da imagem.

### Observabilidade
- ~~`spring-boot-starter-actuator` + Micrometer (Prometheus/Grafana).~~ ✅
- ~~Logs estruturados em JSON (Logback encoder).~~ ✅

### Performance
- Cache de relatórios pesados com Spring Cache (Caffeine local ou Redis).
- Testes de carga com k6 ou JMeter — especialmente depois de ligar paginação real.

### Funcionalidades de produto
- Recuperação de senha / "esqueci minha senha" por e-mail.
- Notificações (e-mail ou push) de lembrete de consulta.
- Exportação dos relatórios em PDF / CSV.
- Auditoria com `@CreatedBy` / `@LastModifiedBy` (Spring Data Auditing).
- Versionamento de API (`/api/v1/...`).
- Internacionalização com `MessageSource` se houver intenção de outro idioma.

---

## 🌐 Front-end

- Localização: `C:\Users\pedri\OneDrive\Área de Trabalho\Estudos\Workspace\Angular\angular-ui-consultas-medicas`
- Status: **em andamento**, será retomado depois.
- Repositório público de referência: [angular-ui-consultas-medicas](https://github.com/wastecoder/angular-ui-consultas-medicas).
- Integração: CORS já está liberado em `CorsConfig` para `http://localhost:4200` com os métodos `GET`, `POST`, `PUT`, `DELETE`, `PATCH`.

---

## 🗺️ Próximos passos

Ordem cronológica sugerida, do que precisa sair primeiro até o que pode esperar. As tarefas vêm das seções **"O que pode ser melhorado"** e **"O que pode ser adicionado futuramente"** acima — aqui só estão reorganizadas.

### 1. ~~Segurança crítica (bloqueador antes de qualquer deploy)~~ ✅
1. Tirar `jwt-private.key` e `jwt-public.key` de `src/main/resources/`, regerar o par e carregar via variável de ambiente.
2. Mover senha do Postgres em `application-dev.yml` e o admin default `admin/123456` de `SecurityConfig` para variáveis de ambiente.
3. Limpar o histórico do Git removendo os segredos versionados.
4. Implementar **rate limit** em `/auth/login` para mitigar força bruta.

### ~~2. Limpeza rápida e padronização (ganho fácil antes de novas features)~~ ✅
1. Remover linhas comentadas em `MedicoServiceImpl.java:111` e `PacienteServiceImpl.java:104`.
2. Criar classe `AppConstants` para centralizar os magic numbers (`3600` do `JwtService`, `480` do `ConsultaCadastroDto`, `1440` do `RelatorioProdutividadeServiceImpl`, datas-âncora do `RelatorioFinanceiroServiceImpl`) e o tamanho/página default de paginação (substituindo o `defaultValue = "5"` espalhado).

### ~~3. Validação e autorização~~ ✅
1. ~~Adicionar `@FutureOrPresent` no `ConsultaAtualizacaoDto`.~~ ✅ (resolvido via regra `ConsultaRules#verificarReagendamentoNoPassado` no service, para não bloquear transições de status de consultas vencidas)
2. ~~Adicionar `@Size`/`@Pattern` para username/senha em `LoginDTO`.~~ ✅ (apenas `@Size`, espelhando `UsuarioCadastroDto`)
3. ~~Formalizar `@PreAuthorize` no `UsuarioController` em vez de depender do fallback `anyRequest()`.~~ ✅

### ~~4. Tratamento de exceções~~ ✅
1. ~~Adicionar handler para `ConstraintViolationException` (cobrir validação em `@PathVariable`/`@RequestParam`).~~ ✅ (handler em `GlobalExceptionHandler` + `@Validated` com `@Min`/`@Max` aplicado nos controllers de domínio e de relatório para dar uso real)
2. ~~Adicionar handler para `TransactionSystemException`.~~ ✅ (desempacota `getRootCause()`: 400 quando é `ConstraintViolationException`, 500 caso contrário)

### ~~5. Paginação ampla~~ ✅
1. ~~Migrar `PacienteController#listarTodosPacientes`, `ConsultaController#listarTodasConsultas` e `UsuarioController#listarUsuarios` para `PageResponse`.~~ ✅ (paginação real no service/repositório, seguindo o padrão do `MedicoController`)
2. ~~Migrar todos os endpoints de relatório que devolvem `List` para retorno paginado.~~ ✅ (23 endpoints; controllers usam `PageResponse.fromList(...)` para evitar reescrita de `@Query` com `GROUP BY`)

> Ao adicionar `@RequestParam` de paginação nos novos endpoints, usar `AppConstants.PAGINACAO_PAGINA_DEFAULT` e `AppConstants.PAGINACAO_TAMANHO_DEFAULT` em vez de literais `"0"` / `"5"`.

### ~~6. Cobertura de testes~~ ✅
1. ~~Criar testes de controller em `src/test/java/.../controllers/` (item `[ ]` do README).~~ ✅ (10 `*ControllerTest` em `@WebMvcTest` cobrindo happy path + 401/403 + validação de DTO; matriz de roles isolada em `TestSecurityConfig`)
2. ~~Cobrir os 6 `Relatorio*ServiceImpl`.~~ ✅ (Mockito por padrão + `RelatorioFinanceiroServiceImplJpaTest` com `@DataJpaTest` validando o JPQL agregado real)
3. ~~Cobrir o `UserDetailsServiceImpl`.~~ ✅
4. ~~Adicionar testes de integração `@SpringBootTest` + `MockMvc` cobrindo o fluxo login → criar consulta → buscar.~~ ✅ (`FluxoConsultaIntegrationTest`; revelou bug de portabilidade SQL no `existeConflitoMedico/Paciente` — corrigido para `INTERVAL '1' MINUTE`)

### ~~7. JWT e autenticação (evolução depois da base sólida)~~ ✅
1. ~~Externalizar a expiração `3600L` do `JwtService`.~~ ✅ (`AppConstants.JWT_EXPIRACAO_SEGUNDOS`)
2. ~~Implementar **refresh token**.~~ ✅ (UUID opaco persistido em `refresh_token`, TTL 7 dias, rotação no `/auth/refresh`; resposta do `/auth/login` agora é `AuthTokenDTO`)
3. ~~Implementar endpoint de **logout** com blacklist/revogação.~~ ✅ (`POST /auth/logout` exige Bearer + refresh; `jti` do access entra em `token_blacklist` via `BlacklistedTokenFilter` e o refresh é revogado; `TokenCleanupScheduler` limpa entradas expiradas)

### ~~8. Documentação Swagger~~ ✅
1. ~~Padronizar `@ApiResponse` (200/400/404) nos controllers de relatório, alinhando com o nível dos controllers de domínio.~~ ✅ (34 endpoints anotados em 6 controllers: 200+400 onde só há `@RequestParam`; 200+400+404 nos 3 endpoints com `@PathVariable`; código de erro com `@Schema(hidden = true)` como nos controllers de domínio)

### ~~9. Infraestrutura e deploy~~ ✅
1. ~~Criar `Dockerfile` e `docker-compose.yml` na raiz (o `application-docker.yml` já existe).~~ ✅ (Dockerfile multi-stage Temurin 17 + compose com app/postgres/healthcheck/bind-mount de `./keys` + `.dockerignore`)
2. ~~Criar `application-prod.yml` para o deploy no Railway citado no README.~~ ✅ (`${DATABASE_URL}`, `ddl-auto: validate`, `popular.banco: false`; seção `prod` adicionada no `.env.example`)
3. ~~Configurar pipeline CI/CD (`.github/workflows/`) rodando `mvn test` + build da imagem.~~ ✅ (workflow `CI` em `push`/`pull_request` na `main`: job `test` com cache Maven + job `docker-build` sem push)

### ~~10. Observabilidade~~ (parcial)
1. ~~Adicionar `spring-boot-starter-actuator` + Micrometer (Prometheus/Grafana).~~ ✅ (actuator + `micrometer-registry-prometheus`; endpoints expostos: `health`, `info`, `metrics`, `prometheus`; `/health` e `/prometheus` públicos, demais restritos a `ADMIN` em `SecurityConfig`; container `prometheus` no `docker-compose.yml` fazendo scrape de `app:8080/actuator/prometheus`)
2. ~~Configurar logs estruturados em JSON via encoder Logback.~~ ✅ (`logback-spring.xml` com `<springProfile>`: console tradicional em dev/test, `LogstashEncoder` JSON em docker/prod; campo fixo `application=api-consultas` e MDC habilitado)

### ~~11. Performance avançada~~ ✅
1. ~~Cache de relatórios pesados com Spring Cache (Caffeine local ou Redis).~~ ✅ (Caffeine in-memory; `CacheConfig` com TTL 60s e 21 caches pré-registrados; `@Cacheable` aplicado nos services dos 5 grupos de relatório — Consulta/Financeiro/Médico/Paciente/Produtividade — só nos métodos sem id e sem período arbitrário; cache feito no service, antes da paginação, para alto hit rate; sem `@CacheEvict`, defasagem aceita ≤ 60s)
2. ~~Testes de carga com k6 ou JMeter, depois da paginação real estar ligada.~~ ✅ (k6 em `loadtest/` com `smoke-relatorios.js`, `load-relatorios.js` e helper `lib/auth.js`; bate nos 4 endpoints mais pesados; README com instruções de instalação e comparativo antes/depois do cache; sem job no CI)

### 12. Funcionalidades de produto (roadmap futuro)
1. ~~Recuperação de senha por e-mail ("esqueci minha senha").~~ ✅ (Mailtrap em dev, token opaco UUID com TTL 15min, rate limit 3/hora, sessões revogadas após reset; novo campo `email` em `Usuario`; `spring-boot-starter-mail` + `EmailService`; endpoints `POST /auth/forgot-password` e `POST /auth/reset-password`)
2. Notificações de lembrete de consulta (e-mail ou push).
3. ~~Exportação dos relatórios em PDF / CSV.~~ ✅ (param `?formato=csv|pdf` em todos os 34 endpoints; CSV via Apache Commons CSV com BOM UTF-8 e separador `;`, PDF via OpenPDF com cabeçalho/título/parâmetros/rodapé "Página X de Y"; `RelatorioExportService` genérico via reflection sobre `RecordComponent[]`; DTOs de objeto único viram tabela chave→valor; export ignora paginação; mantém `@PreAuthorize` e autorização por URL)
4. ~~Auditoria com `@CreatedBy` / `@LastModifiedBy` (Spring Data Auditing).~~ ✅ (4 campos — `createdBy`, `createdDate`, `lastModifiedBy`, `lastModifiedDate` — via `AuditableEntity` herdada por `Pessoa`, `Consulta` e `Usuario`; `AuditorAware<String>` em `AuditingConfig` lê o username do `SecurityContextHolder` e retorna `"system"` quando não há auth, cobrindo seed e schedulers; campos expostos só nos endpoints de detalhe (`GET /{id}`) via sub-objeto `auditoria` com `@JsonInclude(NON_NULL)`, mantendo listagens limpas; testes: `AuditoriaIntegrationTest` (`@DataJpaTest` + `@Import(AuditingConfig)`) cobre criação e update, e `FluxoConsultaIntegrationTest` valida `auditoria.createdBy = "admin"` no fluxo real. **Atenção em prod**: como o esquema é gerenciado por `ddl-auto: validate`, antes do próximo deploy é necessário rodar manualmente `ALTER TABLE` adicionando `created_by`, `created_date`, `last_modified_by`, `last_modified_date` em `medico`, `paciente`, `consulta` e `usuario`.)
5. Versionamento de API (`/api/v1/...`).
6. Internacionalização com `MessageSource`, se outro idioma virar prioridade.

### ~~13. Refatorações arquiteturais~~ ✅
1. ~~**MapStruct** para mapeamento DTO ↔ Entity nas 4 entidades de domínio (`Medico`, `Paciente`, `Consulta`, `Usuario`).~~ ✅ (`@Mapper(componentModel="spring")` em `mappers/`, gerado em build time via `annotation processor` no `pom.xml`; cada mapper expõe `paraEntidade`, `aplicarAtualizacao(@MappingTarget)`, `paraResposta`, `paraRespostaComAuditoria` e `paraRespostaFormatada` (onde aplicável); `ConsultaMapper` usa `@Named` helpers para converter `"HH:mm"`→`LocalTime`, `Integer`→`Duration`, ids→stub `Medico/Paciente` e `Duration`→`Long` minutos; `UsuarioMapper` ignora `senha` (BCrypt continua no service) e usa `disableBuilder=true` para conviver com `@Builder` do Lombok que não vê os campos de auditoria herdados. Métodos manuais `dtoParaXxx()`/`new XxxResposta(entity)` removidos; services `atualizar(...)` agora recebem o DTO direto e chamam `mapper.aplicarAtualizacao`, eliminando blocos de `set*/get*`. Cobertura: `*MapperTest` (~13 testes diretos, `Mappers.getMapper` instancia `*Impl`) + controller/service tests reescritos para usar o mapper como `@Spy` ou via `@Import(MapperImpl.class)` no `@WebMvcTest`.)
2. ~~**Specifications** nos services de listagem, substituindo cadeias de `if` por composição de `Specification<T>`.~~ ✅ (Novo pacote `repositories/specifications/` com `MedicoSpecifications`, `PacienteSpecifications`, `ConsultaSpecifications` — classes utilitárias com métodos estáticos retornando `Specification<T>` ou `null` quando o filtro não é informado, permitindo `Specification.where(a).and(b).and(c)` ignorar nulos automaticamente. Repositories agora estendem `JpaSpecificationExecutor<T>`; 10 métodos derivados órfãos removidos (`findByAtivo`, `findByNomeContainingIgnoreCaseAndAtivo`, `findByCrmSiglaAndCrmDigitos`, `findByCpf`, `findBySexoAndAtivo`, `findByStatus`, `findByMedicoAndStatus`, `findByPacienteAndStatus`, `findByMedicoAndPacienteAndStatus`, `findByDataAtendimentoAndStatus`). Services perderam as 4–5 prioridades de `if`; o `ConsultaServiceImpl` mantém a sobrescrita de `medicoId`/`pacienteId` para usuários `MEDICO`/`PACIENTE` antes da Specification. **Mudança de contrato HTTP**: `ativo=null` e `status=null` deixam de virar default `true`/`AGENDADA` — agora não aplicam filtro; combinações antes ignoradas pela prioridade (ex.: `?nome=Ana&sexo=FEMININO&ativo=true` no Paciente) passam a funcionar. Cobertura: `*SpecificationsTest` em `@DataJpaTest` validando contra H2.)

### 14. Front-end
1. Retomar o desenvolvimento do `angular-ui-consultas-medicas` (CORS já está liberado para `http://localhost:4200`).

### 15. Documentação
> Plano definido em 2026-05-21, espelhando o molde do projeto `picpay-simplificado`
> (pasta `doc/` modular + índice próprio + ADRs). Conjunto expandido em relação ao
> picpay porque este projeto tem segurança e relatórios bem mais extensos.

**Documentos — pasta `doc/` (7 arquivos) + subpasta `doc/adr/` (7 ADRs):**

- [ ] `doc/ARCHITECTURE.md` — camadas, estrutura de pacotes, modelo de domínio, padrões
      transversais (Specifications, MapStruct, DTOs), fluxos críticos, decisões.
- [ ] `doc/DEVELOPMENT.md` — pré-requisitos, subir ambiente, comandos Maven, profiles,
      variáveis de ambiente, seed, chaves JWT, Flyway, Docker, CI/CD, troubleshooting.
- [ ] `doc/DOCUMENTATION.md` — API REST de domínio (usuários, médicos, pacientes,
      consultas): convenções, erros HTTP, endpoints detalhados com payloads, Swagger.
- [ ] `doc/SECURITY.md` — JWT RS256, refresh token, blacklist, endpoints `/auth/*`,
      recuperação de senha, rate limiting, RBAC (papéis), CORS.
- [ ] `doc/RELATORIOS.md` — 6 famílias de relatórios (33 endpoints), exportação
      CSV/PDF, cache Caffeine.
- [ ] `doc/TESTS.md` — estratégia (pirâmide), estrutura de pastas, perfil de teste,
      tipos de teste, como rodar e adicionar testes.
- [ ] `doc/README.md` — índice da pasta: tabela de documentos, tabela de ADRs, guia
      "por onde começar" por persona, convenções de manutenção.
- [ ] `doc/adr/` — 7 ADRs no padrão Status · Contexto · Decisão · Alternativas · Consequências:
  - `0001-arquitetura-em-camadas.md`
  - `0002-filtros-com-jpa-specifications.md`
  - `0003-mapeamento-de-dtos-com-mapstruct.md`
  - `0004-jwt-rs256-com-refresh-token.md`
  - `0005-cache-caffeine-nos-relatorios.md`
  - `0006-exportacao-generica-via-reflection.md`
  - `0007-dtos-como-fronteira-anti-tampering.md`
- [ ] `README.md` (raiz) — reescrito por último como porta de entrada enxuta; o conteúdo
      detalhado de hoje (catálogo de relatórios, observabilidade, recuperação de senha)
      migra para os docs de `doc/`, mantendo no README só resumos + links.

**Ordem de criação (bottom-up — índices por último):**

1. `doc/ARCHITECTURE.md` → 2. `doc/DEVELOPMENT.md` → 3. `doc/DOCUMENTATION.md` →
4. `doc/SECURITY.md` → 5. `doc/RELATORIOS.md` → 6. `doc/TESTS.md` →
7. `doc/adr/` (7 ADRs) → 8. `doc/README.md` → 9. `README.md` (raiz).

**Convenções:** português; tabelas no lugar de prosa; diagramas Mermaid; links cruzados
entre docs em vez de duplicar conteúdo.

---

## 📈 Observabilidade — guia rápido (Actuator + Micrometer + Prometheus + logs JSON)

### O que cada peça faz

- **Spring Boot Actuator**: módulo do Spring que expõe endpoints HTTP de "saúde da aplicação" — health check, build/info, métricas, configurações ativas etc. Toda a engrenagem mora em `/actuator/**`.
- **Micrometer**: a "biblioteca de métricas" do ecossistema Spring. É uma fachada (tipo SLF4J, mas para métricas): seu código fala com `MeterRegistry` e o Micrometer entrega o número no formato que o backend de observabilidade quer (Prometheus, Datadog, New Relic, CloudWatch…). O Boot já registra **dezenas de métricas** automaticamente: latência por endpoint (`http_server_requests_seconds_*`), uso de heap, GC, threads, conexões do HikariCP, requisições do JPA, cache hit/miss etc.
- **Prometheus**: banco de dados de séries temporais. Ele **bate de tempos em tempos** (`scrape_interval: 15s` no nosso caso) no endpoint `/actuator/prometheus` da API, lê as métricas em formato texto, e guarda. Depois você consulta via PromQL ou plota em Grafana.

Fluxo: **seu código → Micrometer → `/actuator/prometheus` → Prometheus scraper → Prometheus DB → Grafana**.

### Endpoints expostos

Configurados via `management.endpoints.web.exposure.include` em `application.yml`:

| Endpoint | Acesso | O que mostra |
|---|---|---|
| `GET /actuator/health` | **público** | `{"status":"UP"}` — usado por probes do Railway/Docker/K8s |
| `GET /actuator/info` | ADMIN | `info.app.*` definido no `application.yml` (nome, versão) |
| `GET /actuator/metrics` | ADMIN | Lista de métricas disponíveis em JSON (`/actuator/metrics/{nome}` mostra valores) |
| `GET /actuator/prometheus` | **público** | Métricas no formato texto que o Prometheus consome |

Outros endpoints (`env`, `beans`, `mappings`, `loggers`, `threaddump`, `heapdump`…) existem no Boot mas **não estão na lista de exposição** — para habilitar, basta acrescentar o nome em `management.endpoints.web.exposure.include`. Eles continuariam restritos a `ADMIN` pelo `SecurityConfig`.

### Como rodar localmente

```bash
docker compose up --build
```

- API: `http://localhost:8080`
- Prometheus UI: `http://localhost:9090`
  - `Status > Targets` → o target `api-consultas` deve aparecer **UP**.
  - Aba `Graph` → digitar `http_server_requests_seconds_count` e dar Execute para ver requisições por endpoint.

Sem o compose, rodando apenas com `./mvnw spring-boot:run`, o `/actuator/prometheus` continua acessível em `http://localhost:8080/actuator/prometheus` — só não há ninguém coletando.

### O que dá pra fazer com isso

**1. Operacional / SRE**
- **Health probe**: Railway e qualquer orquestrador (Docker Swarm, K8s) podem chamar `/actuator/health` para decidir se o container está saudável e roteável.
- **Alertas**: configurar regras no Prometheus (`alertmanager`) — ex.: latência p99 acima de 1s por 5 min, taxa de 5xx > 1%, heap acima de 80%, queda de scrape.
- **Dashboards**: ligar Grafana ao Prometheus e ter painéis prontos de JVM, HTTP, HikariCP — existem dashboards públicos importáveis pelo ID (ex.: 4701 para JVM Micrometer).
- **Troubleshooting**: comparar latência por endpoint antes/depois de um deploy; detectar leak de conexão do banco; ver picos de GC.

**2. Front-end (Angular) — sim, dá pra usar**
- **`GET /actuator/health`** é **público** e devolve JSON simples. Use para:
  - Banner no topo da app indicando "API online/offline" (polling de 30s + retry).
  - Tela de admin com cards de status do sistema.
  - Splash screen aguardando a API ficar pronta após cold start no Railway.
- **NÃO consumir `/actuator/prometheus` no front**: o formato é texto OpenMetrics (não JSON), com milhares de linhas, otimizado para scraper. Para mostrar métricas no front, o caminho certo é: front consome um endpoint **seu** (`/relatorios/...` etc.) que internamente usa os mesmos `MeterRegistry`/dados — ou consome a API do Grafana.
- **Atenção a CORS**: hoje o `CorsConfig` libera só `http://localhost:4200`. Quando o Angular for hospedado em outro domínio (Vercel, Netlify, Railway), incluir o domínio na config.

**3. Métricas de negócio (custom)**
O Micrometer não serve só pra métrica técnica — dá pra injetar `MeterRegistry` em qualquer service e criar **KPIs do produto**:

```java
@Service
public class ConsultaServiceImpl implements ConsultaService {

    private final Counter consultasAgendadas;

    public ConsultaServiceImpl(MeterRegistry registry) {
        this.consultasAgendadas = Counter.builder("consultas_agendadas_total")
                .description("Total de consultas agendadas com sucesso")
                .tag("application", "api-consultas")
                .register(registry);
    }

    public Consulta agendar(...) {
        // ...
        consultasAgendadas.increment();
        return consulta;
    }
}
```

Daí em Grafana você plota:
- Consultas agendadas por hora.
- Taxa de cancelamento por dia (`Counter` de cancelamentos / `Counter` de agendamentos).
- Pacientes ativos no momento (`Gauge` baseado em `repository.countByAtivoTrue()`).
- Latência média do `/relatorios/financeiro/*` (já vem de graça via `http_server_requests`).

### Próximos passos sugeridos (fora desta tarefa)

- Adicionar **Grafana** ao `docker-compose.yml` apontando para o Prometheus.
- Criar um arquivo de **alert rules** do Prometheus (ex.: `prometheus/alerts.yml`).
- Migrar para **OpenTelemetry** (tracing distribuído) se um dia houver microserviços.
- Em produção, considerar **basic auth** ou tunneling (VPN/Tailscale) no `/actuator/prometheus`, em vez de mantê-lo totalmente público.
