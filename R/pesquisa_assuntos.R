validar_tribunal_pesquisa <- function(tribunal) {
  if (!is.character(tribunal) || length(tribunal) != 1L ||
      is.na(tribunal) || !nzchar(trimws(tribunal))) {
    cli::cli_abort("{.arg tribunal} deve ser uma sigla n\u00E3o vazia.")
  }

  toupper(trimws(tribunal))
}

executar_pesquisa_datajud <- function(tribunal, consulta, cliente,
                                      pagina = NULL, coleta = FALSE,
                                      endpoint = aux_retorna_endpoint(tribunal)) {
  resposta <- requisitar_api_datajud(cliente, endpoint, consulta)

  resultado <- novo_datajud_resultado(
    resposta = resposta,
    tribunal = tribunal,
    consulta = consulta,
    pagina = pagina
  )
  numero <- consulta$query$match$numeroProcesso
  if (!is.null(numero)) {
    encontrados <- campo_texto(lapply(resultado$hits, "[[", "_source"), "numeroProcesso")
    if (anyNA(encontrados) || any(gsub("[^0-9]", "", encontrados) != numero)) {
      cli::cli_abort("A API retornou um processo diferente do CNJ informado.",
                     class = c("datajud_erro_conteudo", "datajud_erro_http"))
    }
  }
  if (coleta) {
    resultado$corpo_http <- attr(resposta, "corpo_http", exact = TRUE)
  }
  resultado
}

datajud_pesquisar_processos <- function(
    tribunal,
    ...,
    assunto_codigo = NULL,
    classe_codigo = NULL,
    orgao_codigo = NULL,
    size = 100L,
    cursor = NULL,
    exigir_todos_assuntos = FALSE,
    ajuizamento_de = NULL,
    ajuizamento_ate = NULL,
    grau = NULL,
    campos = NULL,
    cliente = NULL) {
  argumentos <- list(...)
  tribunal <- validar_tribunal_pesquisa(tribunal)
  consulta <- criar_query_datajud(
    assunto_codigo = assunto_codigo,
    classe_codigo = classe_codigo,
    orgao_codigo = orgao_codigo,
    size = size,
    cursor = cursor,
    exigir_todos_assuntos = exigir_todos_assuntos,
    ajuizamento_de = ajuizamento_de,
    ajuizamento_ate = ajuizamento_ate,
    grau = grau,
    campos = campos
  )
  cliente <- resolver_cliente_posicional(
    argumentos,
    cliente,
    "datajud_pesquisar_processos"
  )
  executar_pesquisa_datajud(
    tribunal = tribunal,
    consulta = consulta,
    cliente = cliente
  )
}

validar_pausa_paginacao <- function(pausa) {
  valido <- is.numeric(pausa) &&
    length(pausa) == 1L &&
    is.finite(pausa) &&
    pausa >= 0 &&
    pausa <= 60
  if (!valido) {
    cli::cli_abort(
      "{.arg pausa} deve ser um n\u00FAmero entre 0 e 60 segundos."
    )
  }
  pausa
}

aguardar_proxima_pagina <- function(pausa) {
  if (pausa > 0) {
    Sys.sleep(pausa)
  }
  invisible(NULL)
}

validar_resultado_paginacao <- function(resultado) {
  valido <- inherits(resultado, "datajud_resultado") &&
    is.list(resultado$hits) &&
    is.list(resultado$consulta) &&
    is.list(resultado$metadados) &&
    "proximo_cursor" %in% names(resultado$metadados) &&
    is.character(resultado$metadados$tribunal) &&
    length(resultado$metadados$tribunal) == 1L &&
    !is.na(resultado$metadados$tribunal) &&
    nzchar(resultado$metadados$tribunal)
  if (!valido) {
    cli::cli_abort(
      "{.arg resultado} deve ser criado por datajud_pesquisar_processos()."
    )
  }
  invisible(resultado)
}

datajud_pesquisar_proxima_pagina <- function(
    resultado,
    pausa = 0.1,
    cliente = NULL) {
  validar_resultado_paginacao(resultado)
  pausa <- validar_pausa_paginacao(pausa)
  if (!is.null(cliente)) {
    validar_cliente(cliente)
  }

  cursor <- resultado$metadados$proximo_cursor
  if (is.null(cursor)) {
    return(NULL)
  }
  cursor <- normalizar_cursor_datajud(cursor)
  cliente <- resolver_cliente_datajud(cliente)
  consulta <- resultado$consulta
  consulta$search_after <- I(cursor)
  pagina_atual <- resultado$metadados$pagina
  proxima_pagina <- if (is.integer(pagina_atual) &&
      length(pagina_atual) == 1L && !is.na(pagina_atual)) {
    pagina_atual + 1L
  } else {
    NA_integer_
  }

  aguardar_proxima_pagina(pausa)
  proximo_resultado <- executar_pesquisa_datajud(
    tribunal = resultado$metadados$tribunal,
    consulta = consulta,
    cliente = cliente,
    pagina = proxima_pagina
  )
  ids_repetidos <- intersect(
    extrair_ids_hits(resultado$hits),
    extrair_ids_hits(proximo_resultado$hits)
  )
  if (length(ids_repetidos) > 0L) {
    abortar_paginacao_datajud(
      paste0(
        "A p\u00E1gina seguinte repetiu processo(s) da p\u00E1gina anterior. ",
        "A pagina\u00E7\u00E3o foi interrompida para evitar duplica\u00E7\u00E3o."
      )
    )
  }

  proximo_resultado
}
