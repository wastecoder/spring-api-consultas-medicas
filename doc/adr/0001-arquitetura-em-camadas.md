# ADR-0001 — Arquitetura em camadas com interfaces de serviço e `services/rules`

- **Status:** Aceito — 2026-05-21
- **Contexto da decisão:** estrutura adotada desde o início do projeto.

## Contexto

A API precisa organizar controllers, lógica de negócio e acesso a dados de forma que o
código permaneça testável e que mudanças em uma camada não se propaguem para as outras.
Conforme regras de negócio foram surgindo (validação de agendamento, transições de
status, bloqueios de inativação), os `*ServiceImpl` começaram a crescer e a misturar
orquestração com validação.

## Decisão

Adotar uma arquitetura em camadas clássica, com dois reforços:

1. **Interfaces de serviço.** Para cada serviço existe uma interface (`services/`) e uma
   implementação (`services/implementations/`). Os controllers dependem **apenas da
   interface** — baixo acoplamento e facilidade para mockar em testes.
2. **Camada de regras.** Validações e derivações de negócio reutilizáveis são extraídas
   para classes `*Rules` em `services/rules/` (ex.: `ConsultaRules`, `MedicoRules`),
   testáveis isoladamente, mantendo os `*ServiceImpl` focados em orquestração.

O fluxo é `Controller → Service (interface) → ServiceImpl → Rules + Repository`, com os
mappers chamados no controller. Detalhes em [ARCHITECTURE.md](../ARCHITECTURE.md).

## Alternativas consideradas

- **Service único sem interface.** Menos arquivos, mas acopla o controller à
  implementação e dificulta o mock em `@WebMvcTest`.
- **Regras dentro do `ServiceImpl`.** Concentra tudo num arquivo só; rejeitado porque os
  serviços incharam e as regras ficaram difíceis de testar de forma isolada.
- **Arquitetura hexagonal / ports & adapters.** Mais desacoplamento, porém com excesso de
  cerimônia para um CRUD monolítico de módulo único.

## Consequências

- ✅ Camadas testáveis isoladamente; regras de negócio cobertas por testes dedicados.
- ✅ Troca de implementação de um serviço sem tocar no controller.
- ➖ Mais arquivos (interface + impl + rules) por funcionalidade.
- ➖ É preciso disciplina para decidir o que é "regra" (vai para `Rules`) e o que é
  "orquestração" (fica no `ServiceImpl`).
