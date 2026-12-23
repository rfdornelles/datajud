normalizar_download <- function(x) {
  if (is.character(x) && length(x) == 1L && !is.na(x)) return(abrir_download(x))
  if (inherits(x, "datajud_download")) return(x)
  if (inherits(x, "datajud_resultado")) return(novo_download(list(x), NULL, FALSE))
  if (inherits(x, "datajud_coleta")) x <- list(x)
  if (is.list(x) && length(x) && all(vapply(x, inherits, logical(1), "datajud_coleta"))) {
    return(download_em_disco(x, NULL, TRUE))
  }
  cli::cli_abort("Informe o resultado de datajud_baixar() ou o caminho da pasta da coleta.")
}

resumir_partes <- function(partes) {
  linha <- function(p) {
    m <- p$metadados
    disco <- inherits(p, "datajud_coleta")
    ultimo <- if (disco && length(p$paginas)) p$paginas[[length(p$paginas)]] else m
    list(tribunal = m$tribunal, estado = if (disco) m$estado else "amostra",
         paginas = if (disco) length(p$paginas) else as.integer(length(p$hits) > 0L),
         registros = if (disco) m$registros else length(p$hits),
         total_api = if (is.null(ultimo$total_valor)) NA_real_ else ultimo$total_valor,
         relacao = if (is.null(ultimo$total_relacao)) NA_character_ else ultimo$total_relacao,
         pasta = if (disco) p$diretorio else NA_character_)
  }
  vazia <- tibble::tibble(tribunal = character(), estado = character(), paginas = integer(),
                           registros = double(), total_api = double(), relacao = character(),
                           pasta = character())
  dplyr::bind_rows(c(list(vazia), unname(lapply(partes, linha))))
}

tabela_pagina <- function(hits, tipo, colunas) {
  if (tipo == "bruto") return(hits)
  x <- switch(tipo,
    processos = datajud_ler_processo(hits),
    movimentos = datajud_ler_movimentacoes(hits),
    assuntos = datajud_desaninhar_assuntos(datajud_ler_processo(hits))
  )
  if (is.null(colunas)) x else x[colunas]
}

mapear_paginas <- function(partes, resumo, paginas) {
  mapa <- data.frame(parte = rep(seq_along(partes), resumo$paginas),
                     numero = sequence(resumo$paginas))
  if (!is.null(paginas)) {
    if (!is.numeric(paginas) || !length(paginas) || any(!is.finite(paginas)) ||
        any(paginas != floor(paginas) | paginas < 1 | paginas > nrow(mapa))) {
      cli::cli_abort("Use n\u00fameros inteiros de p\u00e1ginas existentes. A sele\u00e7\u00e3o tem {nrow(mapa)} p\u00e1gina(s).")
    }
    mapa <- mapa[unique(paginas), , drop = FALSE]
  }
  mapa
}

memoria_disponivel <- function() {
  info <- tryCatch(ps::ps_system_memory(), error = function(e) NULL)
  bytes <- function(x) {
    if (is.numeric(x) && length(x) == 1L && is.finite(x) && x >= 0) x else NA_real_
  }
  list(total = bytes(info$total), disponivel = bytes(info$avail))
}

formatar_memoria <- function(x) {
  if (!is.finite(x)) return("indispon\u00edvel")
  if (x < 1024^2) return(sprintf("%.1f KiB", x / 1024))
  if (x >= 1024^3) sprintf("%.2f GiB", x / 1024^3) else sprintf("%.1f MiB", x / 1024^2)
}

estimar_leitura <- function(partes, mapa, ler) {
  caminhos <- vapply(seq_len(nrow(mapa)), function(i) {
    partes[[mapa$parte[i]]]$arquivos[mapa$numero[i]]
  }, character(1))
  tamanhos <- as.numeric(file.size(caminhos))
  memoria <- memoria_disponivel()
  livres <- memoria$disponivel
  amostra <- order(tamanhos)[unique(c(1L, ceiling(length(tamanhos) / 2), length(tamanhos)))]
  medidas <- vapply(amostra, function(i) as.numeric(utils::object.size(ler(i))), numeric(1))
  tabela <- sum(medidas) * sum(tamanhos) / max(1, sum(tamanhos[amostra]))
  pico <- 2 * tabela + max(tamanhos) * 5
  cli::cli_alert_info("Estimativa para a tabela: {formatar_memoria(tabela)}. Pico aproximado: {formatar_memoria(pico)}.")
  cli::cli_alert_info("RAM total: {formatar_memoria(memoria$total)} | Dispon\u00edvel segundo o pacote ps (estimativa): {formatar_memoria(livres)}.")
  if (!is.finite(livres) || !is.finite(pico) || pico > 0.6 * livres || pico > 512 * 1024^2) {
    cli::cli_alert_warning("A leitura pode consumir muita mem\u00f3ria. Para reduzir o uso, escolha paginas ou por_pagina. Continuando...")
  }
}

#' Ler processos, movimentos e assuntos ou consultar os catálogos locais
#'
#' Aceita a saída de [datajud_baixar()] ou a pasta de uma coleta anterior.
#' Por padrão lê todas as páginas. Antes de reunir várias páginas em disco,
#' estima a memória usando até três páginas e segue sem pedir confirmação.
#' A estimativa varia com o conteúdo e a memória disponível no sistema.
#'
#' @param x Resultado do download ou caminho da pasta da coleta.
#' @param tipo Uma de "processos", "movimentos", "assuntos", "bruto",
#'   "resumo" ou "falhas". Em movimentos, o id identifica o registro da API.
#' @param paginas Números das páginas após filtrar tribunais, em ordem de leitura.
#'   Os números começam em 1 e continuam de uma parte à seguinte.
#' @param colunas Nomes das colunas a manter em cada tabela de dados.
#' @param tribunal Sigla, vetor de siglas ou grupo para restringir a leitura.
#' @param por_pagina Função que recebe um lote e devolve, por exemplo, uma contagem.
#' @param catalogo "assuntos", "classes" ou "tribunais". Dispensa download.
#' @param busca Código ou trecho do nome. Também aceita um grupo para tribunais.
#' @param ativos TRUE para ativos, FALSE para inativos ou NULL para ambos na TPU.
#' @param codigo_pai Código pai da TPU. Use NA para consultar as raízes.
#' @param limite Número máximo de itens da TPU ou Inf.
#' @param verboso Mostrar progresso, dicas e estimativas de memória.
#' @param seed Semente local, restaurada ao fim da chamada.
#' @return Tabela em R, lista de registros brutos ou lista dos resultados
#'   de por_pagina. Sem argumentos, mostra exemplos de uso.
#' @export
#' @examples
#' datajud_ler(catalogo = "assuntos", busca = 13390)
#' pasta <- system.file("extdata", "exemplo-coleta", package = "datajud")
#' datajud_ler(pasta, paginas = 1)
#' datajud_ler(pasta, tipo = "movimentos", por_pagina = nrow)
datajud_ler <- function(x = NULL, tipo = "processos", paginas = NULL, colunas = NULL,
                        tribunal = NULL, por_pagina = NULL, catalogo = NULL,
                        busca = NULL, ativos = TRUE, codigo_pai = NULL, limite = 20L,
                        verboso = TRUE, seed = 123L) {
  if (!nargs()) {
    cli::cli_inform(c("Escolha uma coleta ou consulte um cat\u00e1logo local.",
      "i" = 'datajud_ler("dados/tjmg", tipo = "movimentos")',
      "i" = 'datajud_ler(catalogo = "assuntos", busca = "sa\u00fade")'))
    return(invisible(NULL))
  }
  withr::local_seed(validar_seed(seed))
  validar_exigir_todos(verboso, "verboso")
  if (!is.null(catalogo)) {
    if (!is.null(x)) cli::cli_abort("Para consultar um cat\u00e1logo, omita x.")
    dados <- ler_catalogo(catalogo, busca, ativos, codigo_pai, limite)
    if (verboso) {
      cli::cli_alert_info("Cat\u00e1logo local de {catalogo} | {nrow(dados)} resultado(s).")
      if (!nrow(dados)) cli::cli_alert_info("Tente um trecho menor do nome ou use ativos = NULL.")
      else if (catalogo != "tribunais") cli::cli_alert_info("Use o c\u00f3digo na chamada de datajud_baixar().")
    }
    return(dados)
  }
  tipo <- match.arg(tipo, c("processos", "movimentos", "assuntos", "bruto", "resumo", "falhas"))
  x <- normalizar_download(x)
  partes <- x$partes
  resumo <- resumir_partes(partes)
  falhas <- x$falhas
  if (!is.null(tribunal)) {
    siglas <- resolver_siglas(tribunal)
    manter <- resumo$tribunal %in% siglas
    partes <- partes[manter]
    resumo <- resumo[manter, ]
    falhas <- falhas[falhas$tribunal %in% siglas, ]
  }
  if (tipo == "falhas") return(falhas)
  if (verboso && nrow(falhas)) cli::cli_alert_warning('H\u00e1 {nrow(falhas)} ocorr\u00eancia(s). Consulte tipo = "falhas".')
  if (tipo == "resumo") return(resumo)
  if (!is.null(por_pagina) && !is.function(por_pagina)) cli::cli_abort("por_pagina deve ser uma fun\u00e7\u00e3o.")
  modelo <- tabela_pagina(list(), tipo, NULL)
  colunas <- validar_textos_consulta(colunas, "colunas")
  if (length(colunas) && (tipo == "bruto" || !all(colunas %in% names(modelo)))) {
    cli::cli_abort("Confira {.arg colunas}. Colunas dispon\u00edveis: {.val {names(modelo)}}.")
  }
  mapa <- mapear_paginas(partes, resumo, paginas)
  n <- nrow(mapa)
  ler <- function(i) {
    p <- partes[[mapa$parte[i]]]
    if (inherits(p, "datajud_coleta")) p <- datajud_ler_pagina(p, mapa$numero[i])
    tabela_pagina(p$hits, tipo, colunas)
  }
  if (verboso) {
    cli::cli_alert_info("Leitura de {tipo} | {n} p\u00e1gina(s).")
    if (n > 1L && is.null(por_pagina) && all(!is.na(resumo$pasta))) {
      estimar_leitura(partes, mapa, ler)
    }
  }
  if (!n) {
    if (!is.null(por_pagina)) return(list())
    return(tabela_pagina(list(), tipo, colunas))
  }
  if (verboso) {
    painel <- progresso_leitura(partes, mapa, nrow(falhas))
    on.exit(painel$limpar(), add = TRUE)
  }
  lotes <- lapply(seq_len(n), function(i) {
    lote <- ler(i)
    resultado <- if (is.null(por_pagina)) lote else por_pagina(lote)
    if (verboso) painel$pagina(i)
    resultado
  })
  if (verboso && is.null(por_pagina)) painel$reunir()
  dados <- if (!is.null(por_pagina)) lotes else if (tipo == "bruto") {
    do.call(c, lotes)
  } else {
    dplyr::bind_rows(lotes)
  }
  if (verboso) {
    painel$finalizar()
    if (is.data.frame(dados)) cli::cli_alert_success("Linhas de {tipo}: {numero_coleta(nrow(dados))}.")
  }
  dados
}
