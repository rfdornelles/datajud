# datajud 0.2.1

* A leitura em consoles interativos mostra barra, percentual, páginas, processos, velocidade, tempo restante estimado e ocorrências. Scripts recebem um resumo sem mensagens por página.

* A leitura aceita códigos numéricos enviados como texto entre páginas. Valores inválidos geram aviso e NA, preservando a linha e o arquivo original. Datas recebem uma segunda tentativa de conversão.

# datajud 0.2.0

* **Mudança incompatível.** As duas funções públicas são `datajud_baixar()` e
  `datajud_ler()`. O [guia de migração](COMPATIBILIDADE.md#migração-para-020)
  mostra a equivalência dos nomes e argumentos anteriores.
* A amostra informa o limite de 100 registros. `tudo = TRUE` salva as páginas
  e retoma automaticamente. Tribunais, números CNJ e períodos com as duas
  datas explícitas podem usar até quatro sessões simultâneas por padrão.
* A leitura aceita pastas antigas, seleção de páginas e colunas, resumos,
  falhas e processamento por página. A leitura completa estima a memória.
* Movimentos incluem `id`. Os leitores em lote mantêm registros distintos de
  mesmo número CNJ e o esquema das tabelas vazias.
* A seed local padrão é 123. O estado do R é restaurado ao sair.
* A Wiki só é consultada quando a API recusa a chave pública gerenciada.
  Uma verificação semanal propõe atualizações por pull request com revisão manual.

# datajud 0.1.0

* `datajud_coletar_processos()` repete automaticamente a página em caso de
  sobrecarga, timeout ou falha de conexão, com espera crescente e respeito
  ao `Retry-After`. Use `retentar = FALSE` para manter apenas as tentativas
  do cliente. Esse é o padrão quando `max_tentativas = 1`.

* `datajud_coletar_processos()` consulta até quatro tribunais simultaneamente
  com sessões persistentes de `callr`. Ajuste `max_active` ou use 1 para
  execução sequencial. A pausa agora se aplica por tribunal. A retomada
  aceita os manifestos anteriores e a ordem dos resultados é preservada.

* O timeout padrão de `datajud_cliente()` passou de 30 para 180 segundos
  por requisição, inclusive nas coletas com cliente automático.

* `datajud_coletar_processos()` mostra o andamento por tribunal e página,
  as falhas e um resumo da execução. Use `verboso = FALSE` para silenciar
  o progresso.

* `datajud_coletar_processos()` percorre todos os tribunais do catálogo quando
  `tribunal` é omitido e aceita vetores de siglas. Cada tribunal tem um
  manifesto próprio e as coletas são retornadas em uma lista nomeada.
  `datajud_abrir_coleta()` também reabre o diretório pai. Uma única sigla
  mantém o layout e o retorno individuais existentes.
* Os limites padrão de `datajud_coletar_processos()` passam de 10.000 registros
  e 100 páginas para `Inf`. Coletas limitadas anteriormente podem ser retomadas
  omitindo os limites. Para obter o comportamento anterior, informe
  `limite_registros = 10000` e `limite_paginas = 100` junto da sigla desejada.

* A coleta usa Rcpp e RapidJSON para gravar os processos em NDJSON por
  página. O manifesto reutiliza os metadados já serializados e a retomada
  reconstrói o índice de cursores a partir das páginas validadas.

* Atualiza a cópia de contingência da chave pública conforme a Wiki do CNJ
  consultada em 21/12/2026.

* `datajud_pesquisar_processos()` aceita limites inclusivos de ajuizamento em
  UTC, graus de jurisdição e seleção de campos da fonte. A paginação preserva
  essas opções. Respostas parciais sinalizadas pela API geram erro de conteúdo.

* Define guias de contribuição, compatibilidade após 1.0.0 e checklist de
  release, com revisão e merge manuais pelo mantenedor. Versiona a configuração
  de proteção da branch principal e adiciona auditoria de regras e links.

* Adiciona quatro vinhetas sobre autenticação e erros, pesquisa e leitura,
  paginação e retomada, e o dicionário dos retornos. Exemplos sintéticos permitem
  executar os fluxos locais sem rede. O dicionário CSV é verificado contra os
  retornos das fixtures; a CI constrói as vinhetas com transporte bloqueado.

* `datajud_buscar_assunto()` e `datajud_buscar_classe()` localizam códigos nas
  TPU locais sem acessar a rede. A busca ignora caixa e acentos, prioriza código,
  nome exato, prefixo e trecho do nome e permite filtros por status, pai e limite.
  `codigo_pai = NA` lista raízes; `ativos = NULL` inclui ativos e inativos.

* Adiciona `datajud_assuntos` e `datajud_classes`, datasets locais das TPU
  oficiais, com atualização explícita e reproduzível, descoberta de versão,
  manifesto de fontes e hashes. A geração lê HTML legado, recupera ancestrais
  omitidos pelo XLS no SQL oficial e valida conflitos e hierarquia. Datas de
  publicação divergentes entre segmentos são preservadas para auditoria.

* `datajud_abrir_coleta()` reabre coletas gravadas sem materializar hits, e
  `datajud_ler_pagina()` lê explicitamente um único arquivo NDJSON como
  `datajud_resultado`. A abertura rejeita páginas órfãs e adia a validação do
  conteúdo e do checksum para a leitura da página selecionada.
* Objetos `datajud_coleta` e `datajud_resultado` agora têm invariantes
  centralizadas e impressão compacta. Os leitores de processos e movimentações
  aceitam diretamente resultados de pesquisa ou páginas de uma coleta, mas
  rejeitam a materialização implícita de uma coleta inteira.

* `datajud_coletar_processos()` grava coletas extensas incrementalmente, com
  um arquivo NDJSON atômico por página, manifesto versionado, checksums, limites
  seguros e retomada após falhas sem carregar todos os hits na memória.
* `datajud_pesquisar_proxima_pagina()` continua uma pesquisa por `search_after`
  com uma requisição sequencial por chamada, pausa configurável e proteção
  contra cursor ou processos repetidos. Metadados agora registram página e
  cursor utilizado.
* `datajud_pesquisar_classe_orgao()` foi removida. Use
  `datajud_pesquisar_processos()` com os mesmos argumentos `tribunal`,
  `classe_codigo`, `orgao_codigo`, `size` e, quando necessário, `cliente`. A
  nova função retorna `datajud_resultado`; os hits brutos ficam em `$hits`.
* Funções públicas de consulta agora mantêm `cliente = NULL` como último
  argumento e criam um cliente transitório quando ele é omitido. O uso antigo
  do cliente como segundo argumento continua temporariamente disponível com
  aviso de depreciação.
* A nova `datajud_pesquisar_processos()` pesquisa uma página por assunto,
  classe e/ou órgão e retorna `datajud_resultado`, com hits, consulta sanitizada,
  total, relação do total, quantidade recebida e próximo cursor.
* Vetores de assunto usam OR por padrão; `exigir_todos_assuntos` cria um filtro
  por código para expressar AND. Classe aceita um único código, de acordo com a
  cardinalidade do campo `classe.codigo`.
* Resultados possuem impressão compacta e método `tibble::as_tibble()`, cuja
  chave única é `id`; o número do processo permanece um campo informativo.
* `datajud_listar_tribunais()` seleciona localmente tribunais estaduais,
  federais, eleitorais, superiores, trabalhistas, militares estaduais ou toda
  a Justiça comum, sem acessar a rede.
* Um construtor interno puro agora combina assuntos, classes e órgãos em
  consultas estruturadas, valida códigos, tamanho e cursor e inclui ordenação
  estável por `@timestamp` e `id.keyword`.
* O contrato vigente da API Pública agora possui nota técnica e fixture
  versionadas, distinguindo evidência oficial de comportamento apenas
  observado em probes sanitizados.
* Um downloader reproduzível mantém a Wiki completa em
  `.cache/datajud-wiki/` e versiona somente o manifesto com status, data e hash
  de cada página.
* Todo o tráfego HTTP passa por uma camada interna única baseada em `httr2`;
  consultas são listas R serializadas de forma estruturada e a autenticação é
  redigida ao imprimir requisições.
* Erros HTTP agora possuem classes e mensagens acionáveis em português, sem
  incluir URLs, corpos ou credenciais. Somente respostas transitórias (429,
  500, 502, 503 e 504) são repetidas, respeitando `Retry-After` e o limite do
  cliente.
* A chave pública obtida da Wiki do CNJ tem formato e contexto validados antes
  de ser usada; respostas não HTML ou páginas alteradas falham de modo claro.
* A API pública passa a usar `datajud_cliente()` e deixa de criar ou consultar
  objetos no `.GlobalEnv`.
* `datajud_login()` foi removida. Configure a chave por argumento ou pela
  variável `DATAJUD_API_KEY`; na ausência de ambas, o pacote consulta a chave
  pública na Wiki do CNJ e possui uma cópia vigente como contingência.
* `datajud_ler_processo()` e `datajud_ler_movimentacoes()` agora exigem a lista
  de respostas em `base`, retornam tibbles diretamente e não imprimem o objeto.
* A leitura de processos preserva o `id` como chave interna, mantém assuntos
  estruturados em list-column e oferece `datajud_desaninhar_assuntos()` para
  obter uma linha por assunto.
* Leitores de movimentos retornam um esquema vazio estável quando o processo
  não possui movimentos ou quando o campo é omitido.
