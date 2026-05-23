# ADR-0004 — Autenticação JWT RS256 com refresh token e blacklist

- **Status:** Aceito — 2026-05-21

## Contexto

A API é stateless e consumida por um front-end Angular separado. É preciso autenticar
requisições sem manter sessão de servidor, permitir que o token expire rápido (limitando
o dano de um vazamento) sem obrigar o usuário a refazer login a todo momento, e oferecer
um logout que realmente encerre a sessão.

## Decisão

Autenticação baseada em **JWT**, com a API atuando como OAuth2 Resource Server:

- **Access token** assinado com **RSA (RS256)** — chave privada assina, chave pública
  valida. TTL curto de **1 hora**. Os papéis vão no claim `scope` (já com prefixo
  `ROLE_`); o `jti` identifica o token para revogação.
- **Refresh token** opaco (UUID) persistido em `refresh_token`, TTL de **7 dias**, com
  **rotação**: cada uso emite um par novo e descarta o antigo.
- **Logout com blacklist**: o `jti` do access vai para `token_blacklist` e o refresh é
  revogado. O `BlacklistedTokenFilter` rejeita tokens revogados; o
  `TokenCleanupScheduler` limpa entradas expiradas.

Detalhes em [SECURITY.md](../SECURITY.md).

## Alternativas consideradas

- **Sessão de servidor (stateful).** Logout trivial, mas quebra a natureza stateless e
  exige sticky sessions / store compartilhado para escalar.
- **JWT assinado com HMAC (HS256).** Mais simples (segredo único), porém o mesmo segredo
  assina e valida — RS256 permite distribuir só a chave pública para validação.
- **JWT sem refresh nem blacklist.** Simples, mas obriga a escolher entre TTL longo
  (inseguro) e relogin constante (ruim para UX), e não há como invalidar um token.

## Consequências

- ✅ Validação stateless e barata do access token; logout efetivo via blacklist.
- ✅ TTL curto + refresh rotativo equilibram segurança e experiência do usuário.
- ➖ A blacklist e a tabela de refresh tokens reintroduzem estado no banco — mitigado
  pelo scheduler de limpeza.
- ➖ É preciso gerenciar o par de chaves RSA (geração, rotação, proteção da chave
  privada) — ver [DEVELOPMENT.md §9](../DEVELOPMENT.md#9-chaves-jwt).
