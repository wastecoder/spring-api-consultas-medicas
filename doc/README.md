# Documentação — API de Consultas Médicas

Esta pasta concentra a documentação técnica do back-end. O [`README.md` da raiz](../README.md)
é a porta de entrada; aqui está o detalhamento por tema.

## Documentos

| Documento | Para quê serve |
|---|---|
| [ARCHITECTURE.md](ARCHITECTURE.md) | Camadas, estrutura de pacotes, modelo de domínio, padrões transversais e fluxos críticos |
| [DOCUMENTATION.md](DOCUMENTATION.md) | Referência da API REST de domínio (usuários, médicos, pacientes, consultas) |
| [SECURITY.md](SECURITY.md) | JWT, refresh token, revogação, recuperação de senha, rate limiting e papéis |
| [RELATORIOS.md](RELATORIOS.md) | Catálogo dos 33 endpoints de relatório, exportação CSV/PDF e cache |
| [DEVELOPMENT.md](DEVELOPMENT.md) | Setup local, profiles, variáveis de ambiente, Docker, CI e troubleshooting |
| [TESTS.md](TESTS.md) | Estratégia de testes, estrutura e como rodar/adicionar testes |
| [adr/](adr/) | Architecture Decision Records — o "porquê" das decisões estruturais |

## ADRs

| ADR | Tema |
|---|---|
| [0001](adr/0001-arquitetura-em-camadas.md) | Arquitetura em camadas com interfaces de serviço e `services/rules` |
| [0002](adr/0002-filtros-com-jpa-specifications.md) | Filtros dinâmicos com JPA Specifications |
| [0003](adr/0003-mapeamento-de-dtos-com-mapstruct.md) | Mapeamento de DTOs com MapStruct |
| [0004](adr/0004-jwt-rs256-com-refresh-token.md) | Autenticação JWT RS256 com refresh token e blacklist |
| [0005](adr/0005-cache-caffeine-nos-relatorios.md) | Cache Caffeine nos relatórios |
| [0006](adr/0006-exportacao-generica-via-reflection.md) | Exportação genérica de relatórios via reflection |
| [0007](adr/0007-dtos-como-fronteira-anti-tampering.md) | DTOs como fronteira contra Web Parameter Tampering |

## Por onde começar

- **Conhecer o projeto?** Comece pelo [README da raiz](../README.md).
- **Quer usar a API?** → [DOCUMENTATION.md](DOCUMENTATION.md) (endpoints de domínio) e
  [RELATORIOS.md](RELATORIOS.md) (relatórios). Para autenticar, [SECURITY.md](SECURITY.md).
- **Quer rodar localmente?** → [DEVELOPMENT.md](DEVELOPMENT.md).
- **Quer entender o código?** → [ARCHITECTURE.md](ARCHITECTURE.md).
- **Quer mexer ou adicionar testes?** → [TESTS.md](TESTS.md).
- **Quer entender por que uma decisão foi tomada?** → [adr/](adr/).

## Convenções de manutenção

- Documentação em **português**; termos técnicos em inglês quando consagrados.
- Prefira **tabelas** a prosa para campos, status, comandos e variáveis.
- Use **diagramas Mermaid** — renderizam no GitHub e versionam como código.
- **Linke entre documentos** em vez de duplicar conteúdo.
- Ao tomar uma decisão estrutural, **adicione um ADR** antes de mudar o código; ADRs são
  datados e imutáveis (uma decisão revista vira um ADR novo que substitui o anterior).
