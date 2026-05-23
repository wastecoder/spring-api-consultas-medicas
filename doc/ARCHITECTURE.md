# Arquitetura

Visão técnica da API de Consultas Médicas: camadas, estrutura de pacotes, modelo de
domínio, padrões transversais e fluxos críticos.

## Sumário

1. [Visão geral](#1-visão-geral)
2. [Estrutura de pacotes](#2-estrutura-de-pacotes)
3. [Camadas e fluxo de dependência](#3-camadas-e-fluxo-de-dependência)
4. [Modelo de domínio](#4-modelo-de-domínio)
5. [Padrões transversais](#5-padrões-transversais)
6. [Fluxos críticos](#6-fluxos-críticos)
7. [Decisões arquiteturais](#7-decisões-arquiteturais)
8. [Referências](#8-referências)

---

## 1. Visão geral

API REST monolítica em **Spring Boot 3.4.5 / Java 17** para gestão de consultas médicas:
cadastro de médicos, pacientes e usuários, agendamento de consultas com validação de
conflitos, autenticação JWT, controle de acesso por perfil e um catálogo de relatórios
gerenciais. O front-end Angular vive em repositório separado
([angular-ui-consultas-medicas](https://github.com/wastecoder/angular-ui-consultas-medicas)).

```mermaid
flowchart LR
    UI["Front-end Angular<br/>(localhost:4200)"]
    API["API de Consultas Médicas<br/>Spring Boot (8080)"]
    DB[("PostgreSQL")]
    SMTP["SMTP<br/>(Mailtrap / SendGrid)"]
    PROM["Prometheus<br/>(9090)"]

    UI -->|"HTTP + JWT"| API
    API -->|"JPA / Flyway"| DB
    API -->|"recuperação de senha"| SMTP
    PROM -->|"scrape /actuator/prometheus"| API
```

A stack em uma linha: Spring Web + Spring Data JPA + Spring Security (OAuth2 Resource
Server) + Flyway + MapStruct + Caffeine + Actuator/Micrometer. Detalhes de versões em
[DEVELOPMENT.md](DEVELOPMENT.md).

---

## 2. Estrutura de pacotes

Módulo Maven único sob `com.consultas.api_consultas`:

```
com.consultas.api_consultas
├── ApiDeConsultasMedicasApplication   # classe main
├── configs/          # SecurityConfig, CorsConfig, SwaggerConfig, CacheConfig,
│                      # AuditingConfig, GlobalConfig, PopularBancoComDados,
│                      # TokenCleanupScheduler, conversores JPA/parâmetro
├── constants/        # AppConstants — números/strings centralizados
├── controllers/      # 11 endpoints REST (5 de domínio + 6 de relatório)
├── dtos/
│   ├── PageResponse  # wrapper de paginação genérico
│   ├── requisicoes/  # DTOs de entrada (com Bean Validation)
│   └── respostas/    # DTOs de saída; relatorios/<familia>/ para os relatórios
├── entities/         # modelo JPA (Pessoa, Medico, Paciente, Consulta, Usuario, tokens)
├── enums/            # Funcao, Especialidade, Sexo, SiglaCrm, StatusConsulta, FormatoExportacao
├── exceptions/       # exceções de negócio (BusinessRuleException, etc.)
├── export/           # exportação genérica de relatórios em CSV/PDF
├── handlers/         # GlobalExceptionHandler, CustomAccessDeniedHandler
├── mappers/          # mappers MapStruct (DTO ↔ Entity)
├── repositories/     # Spring Data JPA; specifications/ para filtros dinâmicos
├── security/         # JWT, refresh token, blacklist, rate limiting
├── services/
│   ├── *Service      # interfaces — os controllers dependem só delas
│   ├── implementations/  # *ServiceImpl
│   └── rules/        # regras de negócio extraídas (ConsultaRules, etc.)
└── utils/            # SecurityUtil e helpers de conversão/formatação
```

| Sufixo / pacote | Papel | Localização |
|---|---|---|
| `*Controller` | Endpoint REST, anotações Swagger e `@PreAuthorize` | `controllers/` |
| `*Service` (interface) | Contrato de serviço — fronteira do controller | `services/` |
| `*ServiceImpl` | Implementação do serviço | `services/implementations/` |
| `*Rules` | Regras de negócio reutilizáveis e testáveis isoladamente | `services/rules/` |
| `*Repository` | Acesso a dados (Spring Data JPA) | `repositories/` |
| `*Specifications` | Construção de filtros dinâmicos (`Specification<T>`) | `repositories/specifications/` |
| `*Mapper` | Conversão DTO ↔ Entity (MapStruct) | `mappers/` |
| `*Requisicao` / `*Dto` | DTO de entrada com Bean Validation | `dtos/requisicoes/` |
| `*Resposta` / `*RespostaFormatada` | DTO de saída | `dtos/respostas/` |

---

## 3. Camadas e fluxo de dependência

O fluxo de uma requisição atravessa camadas com responsabilidade única, do controller ao
banco. As dependências apontam sempre para baixo, e os controllers dependem apenas das
**interfaces** de serviço (baixo acoplamento) — veja [ADR-0001](adr/0001-arquitetura-em-camadas.md).

```mermaid
flowchart TD
    C["Controller<br/>(REST + @PreAuthorize)"]
    S["Service (interface)"]
    SI["ServiceImpl"]
    R["Rules<br/>(regras de negócio)"]
    M["Mapper<br/>(MapStruct)"]
    REP["Repository<br/>(Spring Data JPA)"]
    SP["Specifications<br/>(filtros dinâmicos)"]
    DB[("PostgreSQL")]

    C --> S
    S -.implementado por.-> SI
    SI --> R
    SI --> REP
    C --> M
    REP --> SP
    REP --> DB
```

| Camada | Responsabilidade | Não faz |
|---|---|---|
| Controller | HTTP, validação `@Valid`, autorização, chamada ao mapper e ao serviço | Regra de negócio, acesso a banco |
| Service (impl) | Orquestração do caso de uso, transações | Detalhe de HTTP |
| Rules | Validações e derivações de negócio reutilizáveis | Acesso a HTTP |
| Mapper | Conversão DTO ↔ Entity | Regra de negócio |
| Repository / Specifications | Consultas e persistência | Regra de negócio |

> Os mappers são chamados **no controller** (entrada → entidade, entidade → resposta);
> o serviço trabalha com entidades. As exceções vão todas para o
> [`GlobalExceptionHandler`](../src/main/java/com/consultas/api_consultas/handlers/GlobalExceptionHandler.java),
> que devolve um `ErrorResponse` uniforme.

---

## 4. Modelo de domínio

`Pessoa` é uma superclasse abstrata (`@MappedSuperclass`); `Medico` e `Paciente` a
estendem. `Usuario` é um agregado separado, referenciado 1:1 por médico e paciente.
`Consulta` liga um médico e um paciente. Toda entidade de domínio herda de
`AuditableEntity`, que registra autoria e datas de criação/modificação.

```mermaid
classDiagram
    class AuditableEntity {
        <<abstract>>
        +String createdBy
        +Instant createdDate
        +String lastModifiedBy
        +Instant lastModifiedDate
    }
    class Pessoa {
        <<abstract>>
        +Long id
        +String nome
        +String email
        +String telefone
        +Boolean ativo
    }
    class Medico {
        +SiglaCrm crmSigla
        +String crmDigitos
        +Especialidade especialidade
    }
    class Paciente {
        +String cpf
        +Sexo sexo
        +LocalDate dataNascimento
    }
    class Consulta {
        +Long id
        +LocalDate dataAtendimento
        +LocalTime horarioAtendimento
        +Duration duracaoEmMinutos
        +LocalDateTime dataAgendamento
        +BigDecimal preco
        +String motivo
        +StatusConsulta status
    }
    class Usuario {
        +Long id
        +String username
        +String email
        +String senha
        +Funcao funcao
        +Boolean ativo
    }

    AuditableEntity <|-- Pessoa
    AuditableEntity <|-- Consulta
    AuditableEntity <|-- Usuario
    Pessoa <|-- Medico
    Pessoa <|-- Paciente
    Medico "1" -- "0..*" Consulta : realiza
    Paciente "1" -- "0..*" Consulta : participa
    Medico "1" --> "1" Usuario : possui
    Paciente "1" --> "1" Usuario : possui
```

**Entidades de apoio à autenticação** (não estendem `Pessoa`): `RefreshToken`,
`TokenBlacklist` e `PasswordResetToken` — detalhadas em [SECURITY.md](SECURITY.md).

**Regras estruturais relevantes:**

- `Medico` — unicidade de `(crmSigla, crmDigitos)` e de `email`.
- `Paciente` — unicidade de `cpf` e de `email`.
- `Usuario` — unicidade de `username` e de `email`.
- `Consulta.dataAgendamento` e `status` são definidos em `@PrePersist` (status inicial
  sempre `AGENDADA`); `duracaoEmMinutos` é um `Duration` mapeado por
  `DurationAttributeConverter`.
- Exclusão de médico/paciente é **soft-aware**: só é permitida quando o registro está
  inativo, e há endpoints dedicados `PATCH /ativar` e `PATCH /inativar`.

---

## 5. Padrões transversais

### 5.1 Filtros dinâmicos com Specifications

As listagens (`/medicos`, `/pacientes`, `/consultas`, `/usuarios`) aceitam vários filtros
opcionais. Em vez de cadeias de `if`, cada filtro é um método estático que devolve um
`Specification<T>` (ou `null` quando o parâmetro não foi informado), e o serviço compõe
tudo com `Specification.where(a).and(b)...`. Os repositórios estendem
`JpaSpecificationExecutor<T>`. Veja [ADR-0002](adr/0002-filtros-com-jpa-specifications.md).

### 5.2 Mapeamento com MapStruct

A conversão DTO ↔ Entity é gerada em tempo de build pelo MapStruct
(`componentModel = spring`). Cada mapper expõe `paraEntidade`, `aplicarAtualizacao`,
`paraResposta` e `paraRespostaComAuditoria`. Veja
[ADR-0003](adr/0003-mapeamento-de-dtos-com-mapstruct.md).

### 5.3 DTOs como fronteira

Entradas e saídas nunca expõem entidades JPA diretamente:

- `dtos/requisicoes/` — DTOs de entrada com Bean Validation; impedem **Web Parameter
  Tampering** (o cliente não consegue setar campos que não deveria). Veja
  [ADR-0007](adr/0007-dtos-como-fronteira-anti-tampering.md).
- `dtos/respostas/` — DTOs de saída; algumas entidades têm uma variante
  `*RespostaFormatada` para exibição amigável, mantida ao lado da forma crua.
- Os campos de auditoria aparecem apenas nos endpoints de detalhe (`GET /{id}`), via
  sub-objeto `auditoria` com `@JsonInclude(NON_NULL)`.

### 5.4 Paginação

Toda listagem devolve `PageResponse<T>` — um record com `content`, `page`, `size`,
`totalElements`, `totalPages`, `first`, `last`, `hasNext`, `hasPrevious`.
`PageResponse.from(Page)` adapta um `Page` do Spring Data; `PageResponse.fromList(...)`
pagina em memória listas já calculadas (usado nos relatórios com `GROUP BY`).

### 5.5 Outros pontos transversais

| Tema | Onde | Resumo |
|---|---|---|
| Tratamento de erros | `handlers/GlobalExceptionHandler` | `@ControllerAdvice` → `ErrorResponse` uniforme |
| Auditoria | `entities/AuditableEntity` + `configs/AuditingConfig` | `@CreatedBy/@CreatedDate/...`; `AuditorAware` lê o usuário do `SecurityContext` |
| Cache | `configs/CacheConfig` | Caffeine in-memory nos relatórios — ver [RELATORIOS.md](RELATORIOS.md) |
| Exportação | pacote `export/` | CSV/PDF genérico — ver [ADR-0006](adr/0006-exportacao-generica-via-reflection.md) |
| Tempo testável | `configs/GlobalConfig` | `Clock` injetável — regras temporais usam `now(clock)` |

---

## 6. Fluxos críticos

### 6.1 Agendamento de consulta

`ConsultaRules` concentra as validações de negócio. O agendamento só persiste se o
médico e o paciente estiverem ativos, não houver conflito de horário e a data/hora cair
em dia útil dentro do horário comercial (08:00–18:00).

```mermaid
sequenceDiagram
    actor Cliente
    participant CC as ConsultaController
    participant CM as ConsultaMapper
    participant CS as ConsultaServiceImpl
    participant CR as ConsultaRules
    participant REP as ConsultaRepository
    participant DB as PostgreSQL

    Cliente->>CC: POST /consultas (ConsultaCadastroDto)
    CC->>CC: @Valid (Bean Validation)
    CC->>CM: paraEntidade(dto)
    CC->>CS: salvar(consulta)
    CS->>CR: validarCadastro(consulta)
    CR->>CR: médico/paciente ativos? dia útil? 08-18h?
    CR->>REP: existeConflitoMedico / existeConflitoPaciente
    alt regra violada
        CR-->>CC: BusinessRuleException → 400
    else válido
        CS->>REP: save(consulta)
        REP->>DB: INSERT (status=AGENDADA)
        CS-->>CC: Consulta
        CC-->>Cliente: 201 Created (ConsultaResposta)
    end
```

As 9 regras de `ConsultaRules`: (1) médico/paciente ativos · (3,4) sem sobreposição de
horário para médico e paciente · (5) dia útil e horário comercial · (7) após a data/hora
só pode ir para `REALIZADA`/`CANCELADA` · (8) não cancelar consulta já realizada ·
(9) não reagendar para o passado.

### 6.2 Exportação de relatório

Qualquer endpoint de relatório aceita `?formato=csv` ou `?formato=pdf`. O serviço calcula
os dados uma vez; o `RelatorioExportService` serializa via reflection sobre os campos do
DTO. Veja [RELATORIOS.md](RELATORIOS.md) e [ADR-0006](adr/0006-exportacao-generica-via-reflection.md).

```mermaid
sequenceDiagram
    actor Cliente
    participant RC as Relatorio*Controller
    participant RS as Relatorio*Service
    participant EX as RelatorioExportService
    participant CACHE as Caffeine

    Cliente->>RC: GET /relatorios/.../x?formato=pdf
    RC->>RS: gerar relatório
    RS->>CACHE: @Cacheable (hit/miss, TTL 60s)
    RS-->>RC: DTO / List<DTO>
    alt formato = JSON
        RC-->>Cliente: 200 (JSON paginado)
    else formato = CSV/PDF
        RC->>EX: exportarLista / exportarObjeto
        EX-->>RC: byte[] + Content-Type
        RC-->>Cliente: 200 (arquivo para download)
    end
```

---

## 7. Decisões arquiteturais

Decisões estruturais são registradas como ADRs em [`doc/adr/`](adr/):

| ADR | Tema |
|---|---|
| [0001](adr/0001-arquitetura-em-camadas.md) | Arquitetura em camadas com interfaces de serviço e `services/rules` |
| [0002](adr/0002-filtros-com-jpa-specifications.md) | Filtros dinâmicos com JPA Specifications |
| [0003](adr/0003-mapeamento-de-dtos-com-mapstruct.md) | Mapeamento de DTOs com MapStruct |
| [0004](adr/0004-jwt-rs256-com-refresh-token.md) | Autenticação JWT RS256 com refresh token e blacklist |
| [0005](adr/0005-cache-caffeine-nos-relatorios.md) | Cache Caffeine nos relatórios |
| [0006](adr/0006-exportacao-generica-via-reflection.md) | Exportação genérica de relatórios via reflection |
| [0007](adr/0007-dtos-como-fronteira-anti-tampering.md) | DTOs como fronteira contra Web Parameter Tampering |

---

## 8. Referências

- [DOCUMENTATION.md](DOCUMENTATION.md) — contrato da API de domínio.
- [SECURITY.md](SECURITY.md) — autenticação, autorização e papéis.
- [RELATORIOS.md](RELATORIOS.md) — catálogo de relatórios.
- [DEVELOPMENT.md](DEVELOPMENT.md) — setup local, profiles e build.
- [TESTS.md](TESTS.md) — estratégia de testes.
