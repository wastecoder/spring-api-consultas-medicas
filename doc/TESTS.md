# Testes

Estratégia, organização e execução da suíte de testes automatizados.

## Sumário

1. [Estratégia](#1-estratégia)
2. [Estrutura de pastas](#2-estrutura-de-pastas)
3. [Perfil de teste](#3-perfil-de-teste)
4. [Tipos de teste](#4-tipos-de-teste)
5. [Como rodar](#5-como-rodar)
6. [Como adicionar um teste novo](#6-como-adicionar-um-teste-novo)

---

## 1. Estratégia

A suíte segue o formato de **pirâmide de testes**: muitos testes unitários rápidos na
base, testes de fatia (slice tests) no meio e poucos testes de integração ponta a ponta
no topo.

```mermaid
flowchart TD
    I["Integração — @SpringBootTest + MockMvc<br/>fluxos completos (poucos)"]
    S["Slice — @WebMvcTest / @DataJpaTest<br/>controllers, repositórios, specifications"]
    U["Unitário — Mockito<br/>services, rules, mappers, segurança (muitos)"]
    I --- S --- U
```

Cada camada da [arquitetura](ARCHITECTURE.md) tem cobertura: repositórios,
specifications, services, rules, mappers, controllers, exportação e segurança — além de
testes de integração validando fluxos reais.

---

## 2. Estrutura de pastas

`src/test/java/` espelha a estrutura de `src/main/java/`:

```
src/test/java/com/consultas/api_consultas/
├── controllers/      # *ControllerTest (@WebMvcTest)
├── repositories/     # *RepositoryTest (@DataJpaTest)
│   └── specifications/   # *SpecificationsTest
├── services/
│   ├── implementations/  # *ServiceImplTest (Mockito) + RelatorioCacheTest
│   └── rules/            # *RulesTest
├── mappers/          # *MapperTest
├── security/         # testes de rate limit, refresh token, blacklist
├── handlers/         # GlobalExceptionHandlerTest
├── export/           # testes de CSV/PDF e formatação
├── auditing/         # AuditoriaIntegrationTest
├── integration/      # FluxoConsultaIntegrationTest, FluxoRecuperacaoSenhaIntegrationTest
└── configs/          # TestSecurityConfig (apoio, não é teste)
```

`src/test/resources/` contém `application-test.yml` e as chaves JWT de teste
(`keys/jwt-test-*.key`).

---

## 3. Perfil de teste

Os testes ativam o perfil `test` automaticamente via `@ActiveProfiles("test")`:

- Banco **H2 in-memory** (`jdbc:h2:mem:testdb`), `ddl-auto: create-drop`.
- **Flyway desabilitado** — as migrations são específicas do PostgreSQL; no H2 o schema
  vem do Hibernate.
- Chaves JWT de teste próprias, em `classpath:keys/`.
- Rate limits com capacidades reduzidas, para tornar os testes de `429` rápidos e
  determinísticos.
- `JavaMailSender` apontando para um host fake (os testes de e-mail mockam o
  `EmailService`).

---

## 4. Tipos de teste

| Tipo | Tecnologia | Cobre | Exemplos de classe |
|---|---|---|---|
| Repositório | `@DataJpaTest` + H2 | Consultas e mapeamento JPA | `ConsultaRepositoryTest`, `MedicoRepositoryTest` |
| Specifications | `@DataJpaTest` + H2 | Filtros dinâmicos | `ConsultaSpecificationsTest`, `MedicoSpecificationsTest` |
| Service | Mockito | Regras de orquestração com dependências mockadas | `MedicoServiceImplTest`, `ConsultaServiceImplTest`, `Relatorio*ServiceImplTest` |
| Rules | Mockito | Regras de negócio isoladas | `ConsultaRulesTest`, `MedicoRulesTest` |
| Mapper | MapStruct (`Mappers.getMapper`) | Conversão DTO ↔ Entity | `ConsultaMapperTest`, `UsuarioMapperTest` |
| Controller | `@WebMvcTest` + `MockMvc` | HTTP, validação de DTO, matriz de papéis (401/403) | `*ControllerTest` + `TestSecurityConfig` |
| Segurança | Mockito / unidade | Rate limit, refresh token, blacklist | `LoginRateLimitServiceTest`, `RefreshTokenServiceTest` |
| Exportação | Unidade | Geração de CSV/PDF | `CsvExporterTest`, `PdfExporterTest` |
| Integração | `@SpringBootTest` + `MockMvc` | Fluxos ponta a ponta | `FluxoConsultaIntegrationTest`, `FluxoRecuperacaoSenhaIntegrationTest`, `AuditoriaIntegrationTest` |

Os testes de controller usam `TestSecurityConfig` para reproduzir a matriz de papéis sem
subir o `SecurityConfig` real. O `RelatorioFinanceiroServiceImplJpaTest` é um caso
especial: usa `@DataJpaTest` para validar o JPQL agregado contra um banco real.

---

## 5. Como rodar

| Comando | Escopo |
|---|---|
| `./mvnw test` | Toda a suíte |
| `./mvnw test -Dtest=MedicoServiceImplTest` | Uma classe |
| `./mvnw test -Dtest=MedicoServiceImplTest#nomeDoMetodo` | Um método |

A suíte também roda no CI a cada `push`/`pull_request` na `main` — ver
[DEVELOPMENT.md §11](DEVELOPMENT.md#11-cicd).

---

## 6. Como adicionar um teste novo

Siga o padrão da camada correspondente:

- **Service** — `@ExtendWith(MockitoExtension.class)`, `@Mock` nas dependências
  (repositórios, rules), `@InjectMocks` no `*ServiceImpl`. Coloque em
  `services/implementations/`.
- **Rule** — Mockito no repositório; injete um `Clock` fixo para regras temporais
  determinísticas. Coloque em `services/rules/`.
- **Controller** — `@WebMvcTest(XxxController.class)`, `MockMvc`, `@MockBean` no service,
  `@Import(TestSecurityConfig.class)`. Cubra o happy path, `401`/`403` e a validação de
  DTO. Coloque em `controllers/`.
- **Repositório / Specifications** — `@DataJpaTest` com H2; persista dados de apoio e
  valide as queries. Coloque em `repositories/` ou `repositories/specifications/`.
- **Integração** — `@SpringBootTest` + `@AutoConfigureMockMvc`, exercitando o fluxo real
  (login → operação → verificação). Coloque em `integration/`.
