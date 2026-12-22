
<!-- README.md is generated from README.Rmd. Please edit that file -->

# datajud

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
<!-- badges: end -->

O `datajud` é um pacote R não oficial para trabalhar com a API Pública
do Datajud, do Conselho Nacional de Justiça (CNJ). Ele tem duas funções
públicas.

- **`datajud_baixar()`** busca processos e informa o progresso.
- **`datajud_ler()`** transforma o resultado em tabelas e consulta os
  catálogos locais.

## Instalação

A instalação a partir do código-fonte requer um compilador C++. O `pak`
instala as dependências de R, incluindo `Rcpp` e `rapidjsonr`.

``` r
install.packages("pak")
pak::pak("rfdornelles/datajud")
library(datajud)
```

## Primeira consulta

``` r
dados <- datajud_baixar("TJMG", assunto = 13390)
processos <- datajud_ler(dados)
movimentos <- datajud_ler(dados, tipo = "movimentos")
```

**O padrão é uma amostra de até 100 registros no total.** A função traz
a primeira página na ordem da API. Se houver várias consultas, percorre
a primeira página de cada uma na ordem informada até atingir o limite. A
amostra fica na memória, a menos que você indique uma `pasta`. Ela pode
se concentrar toda no primeiro tribunal. A amostra não é aleatória nem
representativa.

O cliente é opcional. Para ver exemplos, chame uma das funções sem
argumentos. Com `verboso = FALSE` você pode silenciar o progresso e as
dicas.

## Como encontrar códigos

Os catálogos funcionam sem internet. A pesquisa por nome ignora
maiúsculas e acentos. Confira o nome do item pai quando encontrar
códigos parecidos.

``` r
datajud_ler(catalogo = "assuntos", busca = "dano moral")
datajud_ler(catalogo = "classes", busca = "procedimento comum")
datajud_ler(catalogo = "tribunais", busca = "estadual")
```

Para pesquisar por filtros, escolha uma sigla, um vetor de siglas, um
grupo ou `tribunal = "todos"`. Informe assunto, classe ou órgão. Nomes
de assuntos e classes só são resolvidos automaticamente se houver uma
correspondência exata e única entre os ativos. Também é possível
informar números CNJ como texto, preservando zeros à esquerda. O
tribunal é inferido do número.

``` r
dados <- datajud_baixar(processo = c("0000001-00.2020.8.13.0000", "0000002-00.2020.8.13.0000"))
datajud_ler(dados, tipo = "falhas")
```

## Baixar tudo e retomar

``` r
dados <- datajud_baixar("TJMG", assunto = 13390, tudo = TRUE, pasta = "dados/tjmg")
datajud_ler(dados, tipo = "resumo")
```

Sem `pasta`, o destino é calculado dentro de `dados/datajud`. Cada
página concluída fica em um arquivo NDJSON. **Para retomar, repita a
chamada com os mesmos filtros, ordem, tamanho de página e pasta.** O
pacote confere os arquivos e continua do último cursor salvo. Coletas
antigas com `manifesto.json` de versão 1 continuam legíveis. Use a pasta
que contém o manifesto do tribunal para retomar uma coleta individual.

Se aparecer “pelo menos 10.000”, a API informou um limite inferior. A
coleta segue até uma página vazia ou um total exato. Com `tudo = TRUE`,
falhas temporárias como HTTP 429, timeout e indisponibilidade do
servidor fazem a mesma página ser tentada novamente com espera
crescente. O pacote respeita `Retry-After`. Para encerrar, interrompa o
R ou use `retentar = FALSE` na próxima chamada para limitar as
tentativas às do cliente.

A coleta completa usa até quatro sessões em paralelo entre tribunais ou
números CNJ. Para um tribunal, as páginas dependem do cursor anterior.
Com as duas datas de ajuizamento explícitas e uma pasta nova, a consulta
é dividida em até quatro períodos contíguos, cada um com seu cursor.

``` r
dados <- datajud_baixar(
  "TJMG", assunto = 13390, tudo = TRUE, pasta = "dados/tjmg-2024",
  ajuizamento_de = "2024-01-01", ajuizamento_ate = "2024-12-31"
)
```

As duas datas são inclusivas em UTC. Ajuste `max_active` para limitar o
número de sessões. A ordem da leitura segue as consultas e os períodos,
independentemente da ordem em que terminaram. O acervo da API pode mudar
durante a coleta.

## Ler a pasta

``` r
pasta <- "dados/tjmg"
datajud_ler(pasta, tipo = "resumo")
processos <- datajud_ler(pasta)
primeiros <- datajud_ler(pasta, paginas = 1:3, colunas = c("id", "numero_processo"))
contagens <- datajud_ler(pasta, tipo = "movimentos", por_pagina = nrow)
sum(unlist(contagens))
```

Antes de reunir várias páginas, o pacote estima o consumo de memória,
mostra a memória disponível quando detectável e continua sem pedir
confirmação. Para acervos grandes, `por_pagina` pode resumir cada lote
ou gravá-lo em outro destino. O retorno é uma lista com o que a função
devolveu em cada página. `tipo = "assuntos"` traz as associações por
`id`, `"bruto"` preserva os hits da API e `"falhas"` permite inspecionar
problemas e processos ausentes.

## Autenticação e reprodutibilidade

O pacote usa a chave pública local. Somente uma recusa HTTP 401 ou 403
dessa chave aciona a consulta à Wiki do CNJ. A nova chave só é guardada
na sessão depois de validada. Para configurar uma chave própria, use
`DATAJUD_API_KEY` ou
`cliente = list(api_key = Sys.getenv("MINHA_CHAVE"), timeout = 300)`.
Uma chave fornecida pelo usuário deve ser corrigida na origem se for
recusada.

As duas funções usam `seed = 123` por chamada e restauram o gerador de
números aleatórios do R ao sair. A seed não congela os dados remotos.

## Migração para 0.2.0

A interface foi reduzida a duas funções. Os nomes anteriores saíram de
`datajud::`. A tabela de movimentos ganhou `id` para manter separados
registros com o mesmo número CNJ. Faça a junção com processos usando
`id`. Consulte o [guia de
migração](COMPATIBILIDADE.md#migração-para-020) para adaptar scripts.

## Guias e dicionário dos retornos

As vinhetas incluem exemplos locais executáveis e chamadas à API que
devem ser executadas manualmente. Depois de instalar o pacote com as
vinhetas:

``` r
vignette("autenticacao-e-erros", package = "datajud")
vignette("pesquisa-e-leitura", package = "datajud")
vignette("paginacao-e-coleta", package = "datajud")
vignette("dicionario-retornos", package = "datajud")
```

Na instalação pelo GitHub, use `build_vignettes = TRUE` em
`remotes::install_github("rfdornelles/datajud", build_vignettes = TRUE)`.
Os fontes estão em [vignettes/](vignettes/). O dicionário também está
disponível como CSV em
`system.file("extdata", "dicionario-retornos.csv", package = "datajud")`.
Para validar a documentação na raiz do repositório, execute
`Rscript scripts/verificar_vinhetas.R`: o script instala o pacote em
biblioteca temporária, bloqueia o transporte de rede e verifica os links
entre as vinhetas.

## Contrato da API e cache da Wiki

As decisões sobre campos, tipos, operadores, limites e paginação são
rastreáveis na [nota técnica do contrato](inst/contrato-api-publica.md).
O repositório também contém scripts para atualizar o cache local da Wiki
e executar um probe real sanitizado. O HTML completo permanece em
`.cache/datajud-wiki/`, fora do Git; somente o manifesto de URLs, status
e hashes é versionado.

## Termos da API e licença do pacote

São regimes distintos:

- o código-fonte do pacote `datajud` é software livre sob a licença
  GPL-3-or-later, que permite usar, estudar, modificar e redistribuir o
  software nas condições dessa licença;
- o acesso à API Pública e o uso das informações do Datajud obedecem ao
  [Termo de Uso do
  CNJ](https://datajud-wiki.cnj.jus.br/api-publica/termo-uso/),
  incluindo as restrições e responsabilidades definidas pelo próprio
  CNJ.

Usar o pacote não substitui a leitura nem altera os termos do CNJ. O
projeto não é afiliado ao CNJ e não oferece garantia sobre
disponibilidade, precisão ou atualidade dos dados da API.

## Filosofia e contribuições

O pacote busca facilitar o acesso programático ao Datajud para pessoas
com diferentes níveis de experiência em R. Sua evolução segue práticas
do tidyverse: argumentos explícitos, funções composáveis, retornos
previsíveis e testes reproduzíveis sem rede.

Contribuições, sugestões e relatos de erro são bem-vindos. Consulte o
[guia de contribuição](CONTRIBUTING.md), a [política de
compatibilidade](COMPATIBILIDADE.md) e o [checklist de
release](RELEASE.md). Revisão final, merge e publicação são
responsabilidade do mantenedor. Consulte também o
[roadmap](https://github.com/rfdornelles/datajud/issues?q=is%3Aissue+label%3Aroadmap)
antes de propor mudanças maiores.
