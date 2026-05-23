# ADR-0006 — Exportação genérica de relatórios via reflection

- **Status:** Aceito — 2026-05-21

## Contexto

Cada um dos 33 endpoints de relatório precisa poder ser exportado em **CSV** e **PDF**,
além de JSON. Escrever um exportador específico por relatório significaria dezenas de
classes quase idênticas, todas repetindo a lógica de cabeçalho, formatação de células e
montagem do arquivo.

## Decisão

Um serviço de exportação **genérico**, no pacote `export/`:

- `RelatorioExportService` expõe `exportarLista(...)` e `exportarObjeto(...)`.
- Os dados são lidos por **reflection** sobre os campos do DTO de relatório — o cabeçalho
  vem dos nomes dos campos e cada linha dos valores. DTOs de objeto único viram uma
  tabela chave→valor.
- Implementações por formato: `CsvExporter` (Apache Commons CSV, separador `;`, BOM
  UTF-8) e `PdfExporter` (OpenPDF, com título, parâmetros e rodapé "Página X de Y").
- O controller decide pelo parâmetro `?formato=`; um `ExportContext` carrega título e
  parâmetros do relatório. A exportação ignora a paginação.

## Alternativas consideradas

- **Um exportador por relatório.** Controle total sobre o layout, mas dezenas de classes
  repetitivas e caras de manter.
- **Bibliotecas de relatório (JasperReports).** Poderosas, porém pesadas e com curva de
  aprendizado alta para o que é, na prática, "DTO → tabela".
- **Só CSV.** Mais simples, mas o PDF foi pedido como entregável (relatório pronto para
  imprimir/enviar).

## Consequências

- ✅ Um relatório novo ganha exportação CSV/PDF de graça — basta o DTO.
- ✅ Layout de CSV/PDF consistente entre todos os relatórios.
- ➖ Layout pouco customizável por relatório (todos seguem o mesmo molde de tabela).
- ➖ Reflection acopla a saída aos nomes dos campos do DTO: renomear um campo muda o
  cabeçalho do arquivo exportado.
