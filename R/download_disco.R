# As fronteiras são determinísticas e independem do número de sessões R.
dividir_periodos <- function(tarefas, de, ate) {
  if (length(tarefas) != 1L || is.null(de) || is.null(ate)) return(tarefas)
  inicio <- as.Date(de)
  dias <- as.integer(as.Date(ate) - inicio) + 1L
  if (dias == 1L) return(tarefas)
  limites <- inicio + floor(seq(0, dias, length.out = min(4L, dias) + 1L))
  t <- tarefas[[1L]]
  filtros <- t$consulta$query$bool$filter
  indice <- which(vapply(filtros, function(x) !is.null(x$range$dataAjuizamento), logical(1)))
  lapply(seq_len(length(limites) - 1L), function(i) {
    a <- limites[i]
    b <- limites[i + 1L] - 1L
    consulta <- t$consulta
    consulta$query$bool$filter[[indice]] <- filtro_ajuizamento_datajud(a, b)
    nome <- paste(t$tribunal, format(a, "%Y%m%d"), format(b, "%Y%m%d"), sep = "-")
    tarefa_download(t$tribunal, consulta, nome)
  })
}

indice_download <- function(tarefas) {
  partes <- lapply(tarefas, function(t) t[c("nome", "tribunal", "hash")])
  list(versao = 1L, partes = unname(partes))
}

ler_indice_download <- function(caminho) {
  indice <- ler_manifesto_coleta(caminho)
  valido <- function(x) {
    is.list(x) && identical(names(x), c("nome", "tribunal", "hash")) &&
      all(vapply(x, function(s) is.character(s) && length(s) == 1L && !is.na(s), logical(1))) &&
      grepl("^[A-Z0-9-]+$", x$tribunal) && grepl("^[A-Za-z0-9-]+$", x$nome) &&
      grepl("^[0-9a-f]{32}$", x$hash)
  }
  if (!identical(indice$versao, 1L) || !length(indice$partes) ||
      !all(vapply(indice$partes, valido, logical(1))) ||
      anyDuplicated(vapply(indice$partes, "[[", character(1), "nome"))) {
    abortar_coleta_datajud("O \u00edndice de consultas \u00e9 inv\u00e1lido.", "datajud_erro_coleta_integridade")
  }
  indice
}

preparar_indice_download <- function(pasta, tarefas, retomar) {
  caminho <- file.path(pasta, "indice-datajud.json")
  indice <- indice_download(tarefas)
  recuperar_manifesto_anterior(caminho)
  if (file.exists(caminho)) {
    if (!retomar || !identical(indice, ler_indice_download(caminho))) {
      abortar_coleta_datajud("A pasta possui outra coleta. Confira os filtros e a ordem ou escolha outra pasta.",
                             "datajud_erro_coleta_incompativel")
    }
    return(invisible(NULL))
  }
  nomes <- vapply(tarefas, "[[", character(1), "nome")
  existentes <- list.files(pasta, all.files = TRUE, no.. = TRUE)
  if (length(existentes)) {
    if (!retomar || !all(existentes %in% nomes)) {
      abortar_coleta_datajud("Use uma pasta vazia ou uma coleta compat\u00edvel.",
                             "datajud_erro_coleta_incompativel")
    }
    # Coletas de vários tribunais criadas antes da introdução do índice.
    for (nome in existentes) {
      t <- tarefas[[match(nome, nomes)]]
      m <- ler_manifesto_coleta(file.path(pasta, nome, NOME_MANIFESTO_COLETA_DATAJUD))
      validar_manifesto_coleta(m, file.path(pasta, nome), t$tribunal, t$hash, verificar_checksums = FALSE)
    }
  }
  salvar_manifesto_coleta(indice, caminho)
}

falha_parte <- function(p) {
  t <- list(tribunal = p$metadados$tribunal, processo = p$consulta$query$match$numeroProcesso)
  if (is.null(t$processo)) t$processo <- NA_character_
  if (!is.null(p$metadados$falha)) {
    return(nova_falha(t, "erro", p$metadados$falha$mensagem))
  }
  if (!is.na(t$processo) && p$metadados$registros == 0 && p$metadados$estado == "completa") {
    return(nova_falha(t, "ausente", "Processo n\u00e3o encontrado."))
  }
  NULL
}

download_em_disco <- function(partes, pasta, tudo, erros = list()) {
  falhas <- dplyr::bind_rows(c(list(falhas_vazias()), unname(lapply(partes, falha_parte)), unname(erros)))
  novo_download(partes, pasta, tudo, falhas)
}

abrir_download <- function(pasta) {
  caminho <- file.path(pasta, "indice-datajud.json")
  if (!file.exists(caminho)) {
    partes <- datajud_abrir_coleta(pasta)
    if (inherits(partes, "datajud_coleta")) partes <- list(partes)
    return(download_em_disco(partes, pasta, TRUE))
  }
  indice <- ler_indice_download(caminho)
  partes <- list()
  erros <- list()
  for (t in indice$partes) {
    subpasta <- file.path(pasta, t$nome)
    if (!file.exists(file.path(subpasta, NOME_MANIFESTO_COLETA_DATAJUD))) {
      t$processo <- NA_character_
      erros[[t$nome]] <- nova_falha(t, "pendente", paste("Sem manifesto para", t$nome))
      next
    }
    p <- datajud_abrir_coleta(subpasta)
    if (!identical(t$tribunal, p$metadados$tribunal) || !identical(t$hash, hash_consulta_coleta(p$consulta))) {
      abortar_coleta_datajud("O manifesto diverge do \u00edndice da pasta.", "datajud_erro_coleta_integridade")
    }
    partes[[t$nome]] <- p
  }
  download_em_disco(partes, pasta, TRUE, erros)
}

baixar_disco <- function(tarefas, pasta, tudo, cliente, pausa, max_active, retomar,
                         verboso, seed, ajuizamento_de, ajuizamento_ate) {
  if (is.null(pasta)) {
    resumo <- hash_consulta_coleta(indice_download(tarefas))
    pasta <- file.path("dados", "datajud", paste0(tarefas[[1L]]$tribunal, "-", substr(resumo, 1, 12)))
  }
  pasta <- preparar_diretorio_coleta(pasta)
  raiz <- file.path(pasta, NOME_MANIFESTO_COLETA_DATAJUD)
  if (tudo && !any(file.exists(c(raiz, paste0(raiz, ".anterior"))))) {
    tarefas <- dividir_periodos(tarefas, ajuizamento_de, ajuizamento_ate)
  }
  nomes <- vapply(tarefas, "[[", character(1), "nome")
  varias <- length(tarefas) > 1L
  if (varias) preparar_indice_download(pasta, tarefas, retomar)
  progresso <- iniciar_progresso_coleta(verboso, nomes, pasta, tarefas[[1L]]$consulta$size, NULL)
  if (verboso && tudo && !varias) {
    cli::cli_alert_info("Um cursor. Para dividir por per\u00edodos, informe as duas datas de ajuizamento em uma pasta nova.")
  }
  partes <- stats::setNames(vector("list", length(tarefas)), nomes)
  if (varias && tudo && max_active > 1L) {
    partes <- coletar_em_paralelo(partes, pasta, NULL, NULL, Inf, Inf, pausa, retomar,
                                   cliente, progresso, max_active, tarefas, seed)
  } else {
    restantes <- if (tudo) Inf else 100L
    for (i in seq_along(tarefas)) {
      t <- tarefas[[i]]
      destino <- if (varias) file.path(pasta, t$nome) else pasta
      if (!tudo && file.exists(file.path(destino, NOME_MANIFESTO_COLETA_DATAJUD))) {
        m <- ler_manifesto_coleta(file.path(destino, NOME_MANIFESTO_COLETA_DATAJUD))
        if (m$contagens$paginas > 1 || m$contagens$registros > restantes) {
          cli::cli_abort("A pasta j\u00e1 excede a amostra. Use datajud_ler() ou tudo = TRUE.")
        }
      }
      if (i > 1L) aguardar_proxima_pagina(pausa)
      p <- tryCatch(coletar_processos_tribunal(
        t$tribunal, destino, t$consulta, t$hash, restantes, if (tudo) Inf else 1L,
        pausa, retomar, cliente, progresso, indice = i
      ), datajud_erro_coleta_interrompida = function(e) {
        if (!varias || inherits(e$parent, "datajud_erro_autenticacao")) stop(e)
        NULL
      })
      partes[i] <- list(p)
      if (!is.null(p)) restantes <- restantes - p$metadados$registros
      if (restantes <= 0) {
        partes <- partes[seq_len(i)]
        break
      }
    }
  }
  erros <- list()
  for (i in which(vapply(partes, is.null, logical(1)))) {
    t <- tarefas[[i]]
    subpasta <- file.path(pasta, t$nome)
    if (file.exists(file.path(subpasta, NOME_MANIFESTO_COLETA_DATAJUD))) {
      partes[[i]] <- datajud_abrir_coleta(subpasta)
      if (!is.null(partes[[i]]$metadados$falha)) next
    }
    erros[[t$nome]] <- nova_falha(t, "erro", "Sess\u00e3o interrompida. Repita a chamada para retomar.")
  }
  download_em_disco(Filter(Negate(is.null), partes), pasta, tudo, erros)
}
