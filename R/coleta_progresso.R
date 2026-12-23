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
  cli::cli_alert_info("Consultas: {.strong {p$total}}  |  Processos por p\u00E1gina: {tamanho}")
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
    taxa <- round(p$novos / max(1, as.numeric(difftime(Sys.time(), p$inicio, units = "secs"))))
    cli::cli_h2("Resumo da coleta {.subtle / {tempo}}")
    cli::cli_text(
      "{.strong Consultas}  |  {.green Conclu\u00EDdos: {p$concluidos}}  |  {.yellow Com limite: {p$limitados}}  |  {.red Falhas: {p$falhas}}"
    )
    cli::cli_text(
      "Nesta execu\u00E7\u00E3o  |  {.strong Processos novos: {numero_coleta(p$novos)}}  |  P\u00E1ginas gravadas: {numero_coleta(p$paginas)}"
    )
    cli::cli_text(
      "Em disco  |  J\u00E1 existentes: {numero_coleta(p$anteriores)}  |  {.strong Total: {numero_coleta(p$anteriores + p$novos)}}"
    )
    cli::cli_text("Velocidade m\u00E9dia: {taxa} processos/s")
    for (sigla in names(p$erros)) {
      erro <- p$erros[[sigla]]
      cli::cli_alert_danger("{sigla} | P\u00E1gina {erro$pagina} | {erro$mensagem}")
    }
  }
  invisible(NULL)
}

evento_coleta <- function(p, sigla, evento) {
  ativo <- p$ativos[[sigla]]
  x <- evento$dados
  ativo$inicio <- Sys.time()
  hora <- format(ativo$inicio, "%H:%M:%S")
  if (evento$tipo == "inicio") {
    ativo$registros <- x
    p$anteriores <- p$anteriores + x
    if (x > 0) cli::cli_alert_info("{sigla} Retomada | Processos j\u00E1 gravados: {x}")
  } else if (evento$tipo == "busca") {
    ativo$numero <- x
    ativo$etapa <- "Aguardando API"
    cli::cli_alert_info("{.subtle {hora}} {sigla} | Buscando p\u00E1gina {x}...")
  } else if (evento$tipo == "espera") {
    ativo$etapa <- "Em espera"
    cli::cli_alert_warning("{sigla} | {x}")
  } else if (evento$tipo == "grava") {
    ativo$etapa <- "Gravando"
    cli::cli_alert_info("{.subtle {hora}} {sigla} | Gravando {x} em disco...")
  } else if (evento$tipo == "pagina") {
    ativo$registros <- x$registros
    ativo$etapa <- "Pausa"
    progresso_pagina_coleta(p, list(tribunal = sigla, contagens = x), x$pagina)
  }
  p$ativos[[sigla]] <- ativo
}

finalizar_progresso_remoto <- function(p, sigla, pasta, resultado) {
  ativo <- p$ativos[[sigla]]
  p$ativos[[sigla]] <- NULL
  meta <- resultado$metadados
  if (is.null(meta)) {
    salvo <- tryCatch(ler_manifesto_coleta(file.path(pasta, NOME_MANIFESTO_COLETA_DATAJUD)),
                      error = function(e) NULL)
    falha <- salvo$falha
    if (is.null(falha)) {
      falha <- list(pagina = max(1, ativo$numero), mensagem = "Sess\u00E3o interrompida.")
    }
    p$erros[[sigla]] <- falha
    meta <- list(estado = "parcial", falha = falha, registros = ativo$registros, paginas = 0)
  }
  progresso_resultado_coleta(p, list(
    tribunal = sigla, contagens = meta, estado = meta$estado, falha = meta$falha
  ))
}

painel_coleta <- function(p) {
  if (!length(p$ativos)) return(invisible(NULL))
  fim <- p$concluidos + p$falhas + p$limitados
  pendentes <- p$total - fim - length(p$ativos)
  taxa <- round(p$novos / max(1, as.numeric(difftime(Sys.time(), p$inicio, units = "secs"))))
  linhas <- vapply(names(p$ativos), function(sigla) {
    a <- p$ativos[[sigla]]
    espera <- floor(as.numeric(difftime(Sys.time(), a$inicio, units = "secs")))
    sprintf("%s | P\u00E1gina %s | %s processos | %s (%s s)",
            sigla, a$numero, numero_coleta(a$registros), a$etapa, espera)
  }, character(1))
  tempo <- floor(as.numeric(difftime(Sys.time(), p$inicio, units = "secs")))
  painel <- c(
    sprintf("%d/%d (%d%%) | Conclu\u00EDdos: %d | Ativos: %d | Pendentes: %d | Falhas: %d",
            fim, p$total, floor(100 * fim / p$total), p$concluidos,
            length(p$ativos), pendentes, p$falhas),
    sprintf("Novos: %s | Existentes: %s | Total: %s | P\u00E1ginas: %s",
            p$novos, p$anteriores, p$novos + p$anteriores, p$paginas),
    sprintf("%s processos/s | %s s", taxa, tempo), linhas
  )
  if (isTRUE(p$ansi)) {
    limpar_painel_coleta(p)
    painel[1] <- cli::style_bold(painel[1])
    painel <- cli::ansi_strtrim(painel, max(1, cli::console_width() - 1))
    message(paste(painel, collapse = "\n"))
    p$altura <- length(painel)
  } else {
    # O status do RStudio ocupa uma linha. Alternar detalhes evita truncamento.
    linha <- painel[1 + tempo %% length(painel)]
    cli::cli_status_update(p$painel, "{linha}")
  }
}

limpar_painel_coleta <- function(p) {
  if (!is.null(p$altura)) {
    message(strrep("\033[1A\r\033[2K", p$altura), appendLF = FALSE)
    p$altura <- NULL
  }
}
