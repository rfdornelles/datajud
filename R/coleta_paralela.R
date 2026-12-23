# A chave viaja no ambiente da sessao, fora dos argumentos serializados
# pelo callr. Apenas metadados e eventos de progresso voltam ao coordenador.
nova_sessao_coleta <- function(cliente) {
  op <- callr::r_session_options(
    user_profile = FALSE, system_profile = FALSE,
    env = c(DATAJUD_API_KEY = cliente$api_key, OMP_NUM_THREADS = "1",
            OPENBLAS_NUM_THREADS = "1")
  )
  callr::r_session$new(op, wait = FALSE)
}

executar_tribunal_remoto <- function(args, fonte, exibir, seed = 123L, bloqueio = NULL) {
  withr::local_seed(seed)
  if (!is.null(fonte) && !"datajud" %in% loadedNamespaces()) {
    pkgload::load_all(fonte, compile = FALSE, quiet = TRUE, helpers = FALSE)
  }
  coletar <- get("coletar_processos_tribunal", asNamespace("datajud"))
  args$cliente$api_key <- Sys.getenv("DATAJUD_API_KEY")
  # O coordenador resolve recusas em conjunto, inclusive em modo silencioso.
  attr(args$cliente, "automatica") <- FALSE
  if (exibir || !is.null(bloqueio)) {
    args$evento <- function(tipo, dados) {
      if (tipo == "busca" && !is.null(bloqueio)) {
        while (file.exists(bloqueio)) Sys.sleep(0.1)
      }
      if (!exibir && !tipo %in% c("pagina", "limite")) return(invisible(NULL))
      signalCondition(structure(
        list(tipo = tipo, dados = dados, pid = Sys.getpid()),
        class = c("callr_message", "condition")
      ))
    }
  }
  tryCatch(do.call(coletar, args), datajud_erro_coleta_interrompida = function(e) {
    if (inherits(e$parent, "datajud_erro_autenticacao")) return("autenticacao")
    NULL
  })
}

coletar_em_paralelo <- function(coletas, diretorio, consulta, consulta_hash,
                                limite_registros, limite_paginas, pausa,
                                retomar, cliente, progresso, max_active,
                                tarefas = NULL, seed = 123L) {
  siglas <- names(coletas)
  if (is.null(tarefas)) {
    tarefas <- lapply(siglas, function(s) list(tribunal = s, consulta = consulta, hash = consulta_hash))
  }
  pastas <- file.path(diretorio, siglas)
  # Validar coletas existentes antes de abrir conexoes ou resolver a chave.
  for (i in which(dir.exists(pastas))) {
    pronto <- coletar_processos_tribunal(
      tarefas[[i]]$tribunal, pastas[i], tarefas[[i]]$consulta, tarefas[[i]]$hash, limite_registros,
      limite_paginas, pausa, retomar, cliente, NULL, preparar = TRUE
    )
    if (!is.null(pronto)) {
      coletas[[i]] <- pronto
      if (!is.null(progresso)) {
        progresso$anteriores <- progresso$anteriores + pronto$metadados$registros
        cli::cli_alert_info("{siglas[i]} j\u00E1 em disco. Nenhuma consulta necess\u00E1ria.")
        progresso_resultado_coleta(progresso, list(
          tribunal = siglas[i], estado = pronto$metadados$estado, contagens = pronto$metadados
        ))
      }
    }
  }
  fila <- which(vapply(coletas, is.null, logical(1)))
  if (!length(fila)) return(coletas)
  n <- min(max_active, length(fila))
  if (isTRUE(attr(cliente, "automatica"))) cliente$api_key <- chave_automatica()
  geracao <- 0L
  versoes <- integer(n)
  config <- cliente
  config$api_key <- NULL
  fonte <- getNamespaceInfo(asNamespace("datajud"), "path")
  if (file.exists(file.path(fonte, "Meta", "package.rds"))) fonte <- NULL
  if (!is.null(progresso)) {
    progresso$ativos <- list()
    progresso$erros <- list()
    cli::cli_alert_info("Sess\u00F5es: {n} | Timeout: {cliente$timeout} s | Tentativas: {cliente$max_tentativas}")
  }
  controle <- withr::local_tempdir()
  bloqueios <- file.path(controle, seq_len(n))
  capacidade <- c(limite = n, sucessos = 0)
  sessoes <- vector("list", n)
  ocupacao <- integer(n)
  on.exit({
    for (s in sessoes) if (!is.null(s)) try(s$close(grace = 0), silent = TRUE)
  }, add = TRUE)
  if (!is.null(progresso) && interactive()) {
    progresso$ansi <- cli::is_ansi_tty(stderr()) && !nzchar(Sys.getenv("RSTUDIO"))
    if (progresso$ansi) {
      on.exit(limpar_painel_coleta(progresso), add = TRUE)
    } else {
      progresso$painel <- cli::cli_status("Preparando coleta...", .auto_close = FALSE)
      on.exit(cli::cli_status_clear(progresso$painel), add = TRUE)
    }
  }
  for (j in seq_len(n)) sessoes[[j]] <- nova_sessao_coleta(cliente)
  proximo_painel <- Sys.time()
  while (length(fila) || any(ocupacao > 0L)) {
    atividade <- FALSE
    for (j in seq_len(n)) {
      s <- sessoes[[j]]
      i <- ocupacao[j]
      if (i == 0L && !length(fila)) next
      resposta <- tryCatch({
        if (s$poll_process(0) == "ready") s$read() else if (!s$is_alive()) {
          list(code = 501L)
        }
      }, error = function(e) list(code = 501L))
      if (is.null(resposta)) next
      atividade <- TRUE
      limpar_painel_coleta(progresso)
      if (resposta$code == 301L) {
        anterior <- capacidade[["limite"]]
        capacidade <- ajustar_concorrencia(capacidade, resposta$message$tipo, n)
        if (!is.null(progresso) && anterior != capacidade[["limite"]]) {
          cli::cli_alert_info("Consultas simult\u00e2neas ajustadas para {capacidade[[1L]]}.")
        }
        if (!is.null(progresso) && resposta$message$tipo != "limite") {
          evento_coleta(progresso, siglas[i], resposta$message)
        }
        next
      }
      if (i == 0L && resposta$code != 201L) {
        cli::cli_abort("Falha ao iniciar a sess\u00E3o R da coleta paralela.")
      }
      if (i > 0L) {
        resultado <- resposta$result
        if (identical(resultado, "autenticacao")) {
          if (!isTRUE(attr(cliente, "automatica")) || versoes[j] == 1L) {
            abortar_status_http(401L, autenticada = TRUE)
          }
          if (geracao == 0L) {
            # Confirma a nova chave sem baixar registros. Trabalhadores antigos
            # retomam suas páginas pela nova sessão, sem transportar a chave no IPC.
            requisitar_api_datajud(cliente, aux_retorna_endpoint(tarefas[[i]]$tribunal), list(size = 0L))
            cliente$api_key <- chave_automatica()
            geracao <- 1L
          }
          if (!is.null(progresso)) {
            progresso$anteriores <- progresso$anteriores - progresso$ativos[[siglas[i]]]$registros
            progresso$ativos[[siglas[i]]] <- NULL
          }
          fila <- c(i, fila)
          ocupacao[j] <- 0L
          s$close()
          sessoes[[j]] <- nova_sessao_coleta(cliente)
          versoes[j] <- geracao
          next
        }
        if (inherits(resultado, "datajud_coleta")) {
          coletas[[i]] <- resultado
        }
        if (!is.null(progresso)) {
          finalizar_progresso_remoto(progresso, siglas[i], pastas[i], resultado)
        }
        ocupacao[j] <- 0L
        if (resposta$code != 200L || !is.null(resposta$error)) {
          try(s$close(), silent = TRUE)
          if (length(fila)) sessoes[[j]] <- nova_sessao_coleta(cliente)
          next
        }
      }
      if (!length(fila)) next
      i <- fila[1L]
      fila <- fila[-1L]
      ocupacao[j] <- i
      if (!is.null(progresso)) {
        cli::cli_alert_info("[{i}/{length(siglas)}] {.strong {siglas[i]}} Iniciando coleta")
        progresso$ativos[[siglas[i]]] <- list(
          inicio = Sys.time(), etapa = "Preparando", numero = 0, registros = 0
        )
      }
      args <- list(
        tribunal = tarefas[[i]]$tribunal, diretorio = pastas[i], consulta = tarefas[[i]]$consulta,
        consulta_hash = tarefas[[i]]$hash, limite_registros = limite_registros,
        limite_paginas = limite_paginas, pausa = pausa, retomar = TRUE,
        cliente = config, progresso = NULL, endpoint = aux_retorna_endpoint(tarefas[[i]]$tribunal)
      )
      s$call(executar_tribunal_remoto, list(args, fonte, !is.null(progresso),
        (as.double(seed) + i - 1) %% .Machine$integer.max, bloqueios[j]))
    }
    if (!is.null(progresso) && interactive() && Sys.time() >= proximo_painel) {
      painel_coleta(progresso)
      proximo_painel <- Sys.time() + 1
    }
    if (atividade) {
      # Não interromper requisições em curso. Pausar somente a próxima página.
      ocupados <- which(ocupacao > 0L)
      pausar <- seq_len(n) %in% setdiff(ocupados, utils::head(ocupados, capacidade[[1L]]))
      estado <- file.exists(bloqueios)
      if (any(pausar & !estado)) file.create(bloqueios[pausar & !estado])
      if (any(!pausar & estado)) unlink(bloqueios[!pausar & estado])
    } else Sys.sleep(0.025)
  }
  coletas
}

ajustar_concorrencia <- function(estado, evento, maximo) {
  if (evento == "limite") {
    estado[] <- c(max(1, floor(estado[[1L]] / 2)), 0)
  } else if (evento == "pagina" && estado[[1L]] < maximo) {
    estado[[2L]] <- estado[[2L]] + 1
    if (estado[[2L]] >= 10) estado[] <- c(estado[[1L]] + 1, 0)
  }
  estado
}
