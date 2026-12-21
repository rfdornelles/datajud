# Contadores exclusivos da chamada atual. Uma retomada pode incluir arquivos
# validados de execuções anteriores, inclusive páginas órfãs recuperadas.
iniciar_progresso_coleta <- function(verboso, tribunais, diretorio, tamanho, assuntos) {
  if (!verboso) return(NULL)
  p <- new.env(parent = emptyenv())
  p$inicio <- Sys.time()
  p$total <- length(tribunais)
  p$anteriores <- p$novos <- p$paginas <- 0
  p$concluidos <- p$limitados <- p$falhas <- 0L
  cli::cli_h1("DataJud {.subtle /} Coleta de processos")
  cli::cli_alert_info("Tribunais: {.strong {p$total}}  |  Processos por p\u00E1gina: {tamanho}")
  if (length(assuntos)) {
    codigos <- paste(assuntos, collapse = ", ")
    cli::cli_alert_info("Assuntos: {codigos}")
  }
  cli::cli_alert_info("Destino: {.path {diretorio}}")
  p
}

numero_coleta <- function(x) {
  format(x, big.mark = ".", decimal.mark = ",", scientific = FALSE, trim = TRUE)
}

progresso_pagina_coleta <- function(p, manifesto, pagina) {
  if (is.null(p)) return(invisible(NULL))
  p$novos <- p$novos + pagina$registros
  p$paginas <- p$paginas + 1
  atual <- numero_coleta(manifesto$contagens$registros)
  total <- numero_coleta(pagina$total_valor)
  if (identical(pagina$total_relacao, "eq")) {
    percentual <- floor(100 * manifesto$contagens$registros / max(1, pagina$total_valor))
    andamento <- paste0(atual, " de ", total, " (", min(100, percentual), "%)")
  } else {
    andamento <- paste0(atual, " (API: pelo menos ", total, ")")
  }
  cli::cli_alert_success(
    "{.file {pagina$arquivo}}  {.strong +{numero_coleta(pagina$registros)}}"
  )
  cli::cli_text(
    "  {.strong {manifesto$tribunal}}: {andamento}  |  Novos na coleta: {.strong {numero_coleta(p$novos)}}"
  )
}

progresso_resultado_coleta <- function(p, manifesto) {
  if (is.null(p)) return(invisible(NULL))
  sigla <- manifesto$tribunal
  registros <- numero_coleta(manifesto$contagens$registros)
  paginas <- numero_coleta(manifesto$contagens$paginas)
  if (manifesto$estado == "completa") {
    p$concluidos <- p$concluidos + 1L
    cli::cli_alert_success(
      "{.strong {sigla}} conclu\u00EDdo  |  Processos: {registros}  |  P\u00E1ginas: {paginas}"
    )
  } else if (manifesto$estado == "parcial") {
    p$falhas <- p$falhas + 1L
    cli::cli_alert_danger(
      "{.strong {sigla}} falhou na p\u00E1gina {manifesto$falha$pagina}  |  Processos preservados: {registros}"
    )
    cli::cli_text("  {manifesto$falha$mensagem}")
  } else {
    p$limitados <- p$limitados + 1L
    tipo <- if (manifesto$estado == "limite_paginas") "p\u00E1ginas" else "registros"
    cli::cli_alert_warning(
      "{.strong {sigla}} atingiu o limite de {tipo}  |  Processos: {registros}  |  P\u00E1ginas: {paginas}"
    )
  }
  if (p$concluidos + p$limitados + p$falhas == p$total) {
    segundos <- floor(as.numeric(difftime(Sys.time(), p$inicio, units = "secs")))
    tempo <- sprintf("%02d:%02d:%02d", segundos %/% 3600, segundos %/% 60 %% 60, segundos %% 60)
    cli::cli_h2("Resumo da coleta {.subtle / {tempo}}")
    cli::cli_text(
      "{.strong Tribunais}  |  {.green Conclu\u00EDdos: {p$concluidos}}  |  {.yellow Com limite: {p$limitados}}  |  {.red Falhas: {p$falhas}}"
    )
    cli::cli_text(
      "Nesta execu\u00E7\u00E3o  |  {.strong Processos novos: {numero_coleta(p$novos)}}  |  P\u00E1ginas gravadas: {numero_coleta(p$paginas)}"
    )
    cli::cli_text(
      "Em disco  |  J\u00E1 existentes: {numero_coleta(p$anteriores)}  |  {.strong Total: {numero_coleta(p$anteriores + p$novos)}}"
    )
  }
  invisible(NULL)
}
