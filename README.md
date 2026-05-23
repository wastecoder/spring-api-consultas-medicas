# API de Agendamentos de Consultas Médicas

API REST em **Spring Boot 3.4.5 / Java 17** para gestão de consultas médicas: cadastro de
pacientes, médicos e usuários, agendamento com validação de conflitos de horário,
autenticação JWT, controle de acesso por perfil, relatórios gerenciais e tratamento
uniforme de erros.

O front-end Angular vive em repositório separado:
[Angular UI - Consultas Médicas](https://github.com/wastecoder/angular-ui-consultas-medicas).

> 📚 **Documentação completa em [`doc/`](doc/)** — comece pelo [índice da documentação](doc/README.md).


## Sobre o projeto

A aplicação atende quatro perfis de usuário — **ADMIN**, **RECEPCIONISTA**, **MEDICO** e
**PACIENTE** — cada um com seu próprio conjunto de permissões. Pacientes podem se
cadastrar e marcar consultas; recepcionistas e administradores gerenciam o cadastro
completo e acessam os relatórios da clínica.

Principais recursos:

- CRUD de médicos, pacientes, usuários e consultas, com soft-delete (`ativar`/`inativar`).
- Agendamento com 9 regras de negócio (conflito de horário, dia útil, horário comercial,
  transições de status).
- Autenticação JWT (RS256) com refresh token, logout e recuperação de senha por e-mail.
- 33 endpoints de relatório em 6 famílias, com exportação em CSV e PDF.
- Observabilidade via Actuator + Micrometer/Prometheus e logs estruturados em JSON.


## Diagrama de classes

```mermaid
classDiagram
    class Pessoa {
        <<abstract>>
        +Long id
        +String nome
        +String email
        +String telefone
        +Boolean ativo
    }

    class Paciente {
        +String cpf
        +Sexo sexo
        +LocalDate dataNascimento
    }

    class Medico {
        +SiglaCrm crmSigla
        +String crmDigitos
        +Especialidade especialidade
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

    Pessoa <|-- Paciente
    Pessoa <|-- Medico

    Medico "1" -- "0..*" Consulta : realiza >
    Paciente "1" -- "0..*" Consulta : participa >
    Medico "1" --> "1" Usuario : possui >
    Paciente "1" --> "1" Usuario : possui >
```


## Quickstart

Pré-requisitos: **JDK 17** e **Docker**.

```powershell
Copy-Item .env.example .env          # configuração inicial (uma vez)
docker compose up -d postgres        # sobe o PostgreSQL
./mvnw spring-boot:run               # sobe a API em http://localhost:8080
```

Ou tudo em containers: `docker compose up --build`.

- Swagger UI: `http://localhost:8080/swagger-ui.html`
- Login inicial: `admin` / `123456`

Setup detalhado, profiles, Docker e troubleshooting em [doc/DEVELOPMENT.md](doc/DEVELOPMENT.md).


## Endpoints

| Grupo | Base path | Documentação |
|---|---|---|
| Autenticação | `/auth/*` | [doc/SECURITY.md](doc/SECURITY.md) |
| Usuários, Médicos, Pacientes, Consultas | `/usuarios`, `/medicos`, `/pacientes`, `/consultas` | [doc/DOCUMENTATION.md](doc/DOCUMENTATION.md) |
| Relatórios (6 famílias, 33 endpoints) | `/relatorios/*` | [doc/RELATORIOS.md](doc/RELATORIOS.md) |

O contrato vivo e interativo está no **Swagger UI** (`/swagger-ui.html`).


## Arquitetura

Monólito Spring Boot de módulo único, em camadas: `Controller → Service (interface) →
ServiceImpl → Rules + Repository`. Padrões transversais incluem JPA Specifications para
filtros, MapStruct para mapeamento DTO ↔ Entity, DTOs como fronteira anti-tampering e
cache Caffeine nos relatórios.

Visão completa — pacotes, modelo de domínio, fluxos e decisões — em
[doc/ARCHITECTURE.md](doc/ARCHITECTURE.md) e nos [ADRs](doc/adr/).


## Segurança

Autenticação **JWT RS256** stateless: access token de 1 h + refresh token rotativo de 7
dias, logout com blacklist, recuperação de senha por e-mail e rate limiting nos endpoints
públicos. Autorização por papel, na URL e via `@PreAuthorize`. Detalhes em
[doc/SECURITY.md](doc/SECURITY.md).


## Tecnologias

| Camada | Bibliotecas |
|---|---|
| Linguagem / framework | Java 17, Spring Boot 3.4.5 |
| Persistência | Spring Data JPA, PostgreSQL, Flyway, H2 (testes) |
| Segurança | Spring Security, OAuth2 Resource Server, JWT (Nimbus), BCrypt |
| Mapeamento | MapStruct |
| Cache | Spring Cache + Caffeine |
| Observabilidade | Actuator, Micrometer/Prometheus, Logback JSON |
| E-mail | Spring Mail (Mailtrap em dev) |
| Exportação | Apache Commons CSV, OpenPDF |
| Documentação | springdoc-openapi (Swagger UI) |
| Testes | JUnit 5, Mockito, Spring Security Test |
| Build | Maven |


## Documentação

| Documento | Conteúdo |
|---|---|
| [doc/README.md](doc/README.md) | Índice da documentação e guia de navegação |
| [doc/ARCHITECTURE.md](doc/ARCHITECTURE.md) | Camadas, pacotes, domínio, fluxos e decisões |
| [doc/DOCUMENTATION.md](doc/DOCUMENTATION.md) | API REST de domínio |
| [doc/SECURITY.md](doc/SECURITY.md) | Autenticação, autorização e papéis |
| [doc/RELATORIOS.md](doc/RELATORIOS.md) | Catálogo de relatórios |
| [doc/DEVELOPMENT.md](doc/DEVELOPMENT.md) | Setup local, profiles, Docker e CI |
| [doc/TESTS.md](doc/TESTS.md) | Estratégia e execução de testes |
| [doc/adr/](doc/adr/) | Architecture Decision Records |
