# Uma tarefa equivale a um único cursor. O identificador não contém o CNJ.
tarefa_download <- function(sigla, consulta, nome = sigla, processo = NA_character_) {
  list(tribunal = sigla, nome = nome, consulta = consulta,
       hash = hash_consulta_coleta(consulta), processo = processo)
}

tarefas_cnj <- function(processo, tribunal, size, campos) {
  if (!is.character(processo) || !length(processo) || anyNA(processo)) {
    cli::cli_abort("Informe {.arg processo} como texto para preservar os zeros iniciais.")
  }
  numeros <- vapply(processo, normalizar_numero_cnj, character(1), USE.NAMES = FALSE)
  if (is.null(tribunal)) {
    siglas <- vapply(numeros, function(x) aux_identifica_tribunal(x)[1L], character(1))
  } else {
    if (!length(tribunal) %in% c(1L, length(numeros))) cli::cli_abort("Informe um tribunal ou um por processo.")
    siglas <- rep_len(tribunal, length(numeros))
  }
  siglas <- vapply(siglas, function(t) {
    sigla <- resolver_siglas(t)
    if (length(sigla) != 1L) cli::cli_abort("Informe uma sigla por processo.")
    sigla
  }, character(1), USE.NAMES = FALSE)
  unicos <- which(!duplicated(paste(siglas, numeros)))
  lapply(unicos, function(i) {
    consulta <- list(size = size, query = list(match = list(numeroProcesso = numeros[i])),
      sort = list(list("@timestamp" = list(order = "asc")), list("id.keyword" = list(order = "asc"))))
    if (!is.null(campos)) consulta[["_source"]] <- I(unique(c("id", "numeroProcesso", campos)))
    tarefa_download(siglas[i], consulta, paste0(siglas[i], "-", hash_consulta_coleta(consulta)), numeros[i])
  })
}

nova_falha <- function(t, tipo, mensagem) {
  tibble::tibble(tribunal = t$tribunal, processo = t$processo, tipo = tipo, mensagem = mensagem)
}

falhas_vazias <- function() {
  tibble::tibble(tribunal = character(), processo = character(),
                 tipo = character(), mensagem = character())
}

novo_download <- function(partes, pasta, tudo, falhas = falhas_vazias()) {
  structure(list(partes = partes, pasta = pasta, tudo = tudo, falhas = falhas),
            class = "datajud_download")
}

#' @export
print.datajud_download <- function(x, ...) {
  total <- sum(vapply(x$partes, function(p) {
    if (inherits(p, "datajud_coleta")) p$metadados$registros else length(p$hits)
  }, numeric(1)))
  modo <- if (x$tudo) "Coleta" else "Amostra"
  cli::cli_text("{modo} | {numero_coleta(total)} registros | {nrow(x$falhas)} ocorr\u00eancias")
  if (!is.null(x$pasta)) cli::cli_text("Pasta: {.path {x$pasta}}")
  cli::cli_text("Use {.fun datajud_ler} para transformar os registros em tabela.")
  invisible(x)
}

baixar_amostra <- function(tarefas, cliente, pausa, verboso) {
  partes <- list()
  falhas <- list(falhas_vazias())
  restantes <- 100L
  for (i in seq_along(tarefas)) {
    t <- tarefas[[i]]
    if (i > 1L) aguardar_proxima_pagina(pausa)
    q <- t$consulta
    q$size <- min(q$size, restantes)
    if (verboso) cli::cli_alert_info("{t$tribunal} | Consultando a primeira p\u00e1gina...")
    p <- tryCatch(executar_pesquisa_datajud(t$tribunal, q, cliente),
                  datajud_erro_http = function(e) {
                    if (inherits(e, "datajud_erro_autenticacao") || length(tarefas) == 1L) stop(e)
                    e
                  })
    if (inherits(p, "error")) {
      falhas[[i + 1L]] <- nova_falha(t, "erro", mensagem_falha_coleta(p, cliente))
      next
    }
    if (!is.na(t$processo) && !length(p$hits)) {
      falhas[[i + 1L]] <- nova_falha(t, "ausente", "Processo n\u00e3o encontrado.")
    }
    if (length(p$hits) > q$size) abortar_resposta_pesquisa("A API excedeu o limite solicitado.")
    partes[[t$nome]] <- p
    restantes <- restantes - length(p$hits)
    if (verboso) {
      total <- numero_coleta(p$metadados$total_valor)
      if (p$metadados$total_relacao == "gte") total <- paste("pelo menos", total)
      cli::cli_alert_success("{t$tribunal} | {length(p$hits)} recebidos. Total na API: {total}.")
    }
    if (!restantes) break
  }
  novo_download(partes, NULL, FALSE, dplyr::bind_rows(falhas))
}

configurar_download <- function(cliente, retentar, verboso) {
  if (is.null(cliente)) cliente <- list()
  if (!inherits(cliente, "datajud_cliente")) {
    if (!is.list(cliente) || (length(cliente) &&
        (is.null(names(cliente)) || anyDuplicated(names(cliente)) ||
         !all(names(cliente) %in% names(formals(datajud_cliente)))))) {
      cli::cli_abort("Use uma lista nomeada, por exemplo cliente = list(timeout = 300).")
    }
    cliente <- do.call(datajud_cliente, cliente)
  }
  cliente$verboso <- verboso
  cliente$retentar <- retentar
  cliente
}

#' Baixar uma amostra ou uma coleta de processos do Datajud
#'
#' Sem argumentos, mostra exemplos. Sem `tudo = TRUE`, consulta a primeira
#' página na ordem da API, até 100 registros no total. Use [datajud_ler()]
#' para consultar catálogos ou transformar o retorno em tabelas.
#' @param tribunal Sigla, vetor de siglas, grupo de justiça ou "todos".
#' @param assunto Códigos ou nomes exatos de assuntos ativos.
#' @param classe Um código ou nome exato de classe.
#' @param orgao Código ou vetor de códigos de órgão julgador.
#' @param processo Número CNJ como texto ou vetor de números. Permite inferir o tribunal.
#' @param tudo Se verdadeiro, percorre os resultados e grava páginas retomáveis.
#' @param pasta Diretório de destino. A coleta completa usa uma pasta calculada
#'   em dados/datajud quando omitida. A amostra fica na memória por padrão.
#' @param ajuizamento_de,ajuizamento_ate Datas inclusivas em UTC ou texto AAAA-MM-DD.
#' @param grau Um ou mais graus de jurisdição.
#' @param campos Campos da API a baixar. O id é sempre incluído.
#' @param exigir_todos_assuntos Exigir todos os assuntos em vez de qualquer um.
#' @param tamanho_pagina Registros por página, de 1 a 10.000.
#' @param pausa Intervalo em segundos entre consultas, de 0 a 60.
#' @param max_active Limite global de tarefas simultâneas.
#' @param retomar Reutilizar páginas compatíveis e verificar seus checksums.
#' @param retentar Repetir falhas temporárias sem limite na coleta completa.
#' @param verboso Mostrar progresso e dicas.
#' @param seed Semente local restaurada ao sair. A primeira página não é aleatória.
#' @param cliente Lista opcional com timeout, max_tentativas, api_key e email.
#'   Se omitida, usa a configuração local e consulta a Wiki somente após recusa.
#' @return Objeto datajud_download com partes, pasta, tudo e falhas.
#' @export
#' @examples
#' datajud_baixar()
#' \dontrun{
#' x <- datajud_baixar("TJMG", assunto = 13390)
#' datajud_ler(x)
#' datajud_baixar("TJMG", assunto = 13390, tudo = TRUE, pasta = "dados/tjmg")
#' }
datajud_baixar <- function(tribunal = NULL, assunto = NULL, classe = NULL,
                           orgao = NULL, processo = NULL, tudo = FALSE, pasta = NULL,
                           ajuizamento_de = NULL, ajuizamento_ate = NULL,
                           grau = NULL, campos = NULL, exigir_todos_assuntos = FALSE,
                           tamanho_pagina = 100L, pausa = 0.1, max_active = 4L,
                           retomar = TRUE, retentar = tudo, verboso = TRUE,
                           seed = 123L, cliente = NULL) {
  if (!nargs()) {
    cli::cli_inform(c("Escolha um tribunal e um filtro, ou informe o n\u00famero CNJ.",
      "i" = 'datajud_baixar("TJMG", assunto = 13390)',
      "i" = 'datajud_ler(catalogo = "tribunais")',
      "i" = 'Use tudo = TRUE para baixar todos os resultados.'))
    return(invisible(NULL))
  }
  seed <- validar_seed(seed)
  withr::local_seed(seed)
  for (nome in c("tudo", "retomar", "retentar", "verboso", "exigir_todos_assuntos")) {
    validar_exigir_todos(get(nome), nome)
  }
  size <- validar_size_consulta(tamanho_pagina)
  pausa <- validar_pausa_paginacao(pausa)
  max_active <- validar_limite_coleta(max_active, "max_active")
  if (!is.finite(max_active)) cli::cli_abort("max_active deve ser finito.")
  campos <- validar_textos_consulta(campos, "campos")
  if (is.null(processo)) {
    siglas <- resolver_siglas(tribunal)
    assunto <- resolver_tpu(assunto, "assuntos")
    classe <- resolver_tpu(classe, "classes")
    consulta <- criar_query_datajud(assunto, classe, orgao, size,
      exigir_todos_assuntos = exigir_todos_assuntos, ajuizamento_de = ajuizamento_de,
      ajuizamento_ate = ajuizamento_ate, grau = grau, campos = campos)
    tarefas <- lapply(siglas, tarefa_download, consulta = consulta)
  } else {
    if (length(c(assunto, classe, orgao, grau, ajuizamento_de, ajuizamento_ate))) {
      cli::cli_abort("Use processo ou os filtros de pesquisa separadamente.")
    }
    tarefas <- tarefas_cnj(processo, tribunal, size, campos)
  }
  if (verboso) {
    cli::cli_h1("Datajud | Download de processos")
    if (tudo) cli::cli_alert_info("Coleta completa. Retomada: {retomar}.")
    else cli::cli_alert_info("AMOSTRA | Primeira p\u00e1gina, at\u00e9 100 registros no total.")
    if (length(assunto)) {
      base <- catalogo_local("datajud_assuntos")
      for (id in unique(assunto)) {
        nome <- base$nome[match(id, base$codigo)]
        cli::cli_alert_info("Assunto {id} | {if (is.na(nome)) 'sem nome local' else nome}")
      }
    }
  }
  cliente <- configurar_download(cliente, retentar, verboso)
  if (!tudo && is.null(pasta)) {
    x <- baixar_amostra(tarefas, cliente, pausa, verboso)
  } else {
    x <- baixar_disco(tarefas, pasta, tudo, cliente, pausa, max_active, retomar,
                       verboso, seed, ajuizamento_de, ajuizamento_ate)
  }
  if (verboso) {
    if (nrow(x$falhas)) cli::cli_alert_warning('Consulte datajud_ler(dados, tipo = "falhas").')
    cli::cli_alert_info('Use datajud_ler(dados) ou datajud_ler(dados, tipo = "movimentos").')
    if (!tudo) cli::cli_alert_info("Para baixar tudo, repita a chamada com tudo = TRUE.")
  }
  x
}
