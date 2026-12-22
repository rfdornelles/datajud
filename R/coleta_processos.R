# Orquestração pública da coleta incremental.

#' Coletar processos incrementalmente em arquivos NDJSON
#'
#' Executa a pesquisa página a página e grava cada página concluída em um
#' arquivo NDJSON independente. A função mantém no máximo uma página de hits
#' em memória por tribunal ativo e retorna somente caminhos e metadados. Por padrão, percorre
#' todos os tribunais disponíveis até esgotar os resultados de cada um.
#' As páginas concluídas permanecem disponíveis após falhas e a coleta pode
#' ser retomada com os mesmos filtros e o mesmo diretório.
#'
#' @param tribunal Uma ou mais siglas de tribunal. `NULL` (padrão) ou
#'   `"todos"` seleciona todos os tribunais de [datajud_listar_tribunais()].
#' @param diretorio Diretório obrigatório da coleta. Para vários tribunais,
#'   contém um subdiretório exclusivo por sigla.
#' @param assunto_codigo Vetor opcional de códigos de assunto.
#' @param classe_codigo Código opcional de uma única classe processual.
#' @param orgao_codigo Vetor opcional de códigos de órgão julgador.
#' @param size Quantidade de resultados solicitada por página, entre 1 e
#'   10.000.
#' @param limite_registros Máximo acumulado de registros por tribunal.
#'   O padrão `Inf` permite coletar todos os registros disponíveis.
#' @param limite_paginas Máximo acumulado de páginas com dados por tribunal.
#'   O padrão `Inf` permite percorrer todas as páginas disponíveis.
#' @param pausa Segundos entre páginas do mesmo tribunal, entre 0 e 60.
#' @param retomar Se `TRUE`, retoma uma coleta compatível existente. Se
#'   `FALSE`, exige que ainda não exista manifesto no diretório.
#' @param exigir_todos_assuntos Se `TRUE`, exige todos os assuntos informados;
#'   por padrão, qualquer assunto satisfaz o filtro.
#' @param verboso Se `TRUE` (padrão), exibe no console o andamento por
#'   tribunal e página, as falhas e o resumo de processos novos e existentes.
#'   Use `FALSE` para suprimir as mensagens de progresso.
#' @param max_active Número máximo de tribunais simultâneos (padrão 4).
#'   Use 1 para executar em série. Cada tribunal pagina em ordem e aplica
#'   `pausa` entre suas próprias consultas. Cada sessão paralela consome
#'   memória para uma página e os metadados da coleta.
#' @param cliente Objeto opcional criado por [datajud_cliente()]. Quando `NULL`,
#'   um cliente transitório é criado automaticamente.
#' @param retentar Se `TRUE`, repete a mesma página sem limite após falhas
#'   transitórias de conexão, timeout ou HTTP 408, 429, 500, 502, 503 e 504.
#'   A espera entre rodadas do cliente dobra de 10 até 300 segundos e respeita
#'   valores maiores de `Retry-After`. Interrompa com Esc ou Ctrl+C para
#'   retomar depois. Com `FALSE`, usa apenas as tentativas do cliente.
#'   O padrão `NULL` ativa a repetição salvo se `max_tentativas = 1`.
#'
#' @details Na coleta de vários tribunais, cada tribunal possui seu próprio
#'   manifesto e cursor. Se uma coleta for interrompida durante a paginação,
#'   a função tenta os demais tribunais e informa as interrupções ao final.
#'   Repita a chamada para retomar as coletas incompletas. Os limites finitos,
#'   quando informados, são aplicados a cada tribunal individualmente.
#'
#' @return Para uma única sigla, objeto `datajud_coleta` com caminhos e
#'   metadados. Para vários tribunais ou `"todos"`, uma lista nomeada pela sigla
#'   com um objeto `datajud_coleta` por tribunal. Os hits permanecem em disco.
#' @export
#'
#' @examples
#' \dontrun{
#' coletas <- datajud_coletar_processos(
#'   diretorio = "dados/assuntos",
#'   assunto_codigo = c(899, 900, 4829)
#' )
#' coletas$TJSP$arquivos
#'
#' coleta <- datajud_coletar_processos("TJSP",
#'   diretorio = "coleta-tjsp-899", assunto_codigo = 899)
#' coleta$arquivos
#' }
datajud_coletar_processos <- function(
    tribunal = NULL,
    diretorio,
    assunto_codigo = NULL,
    classe_codigo = NULL,
    orgao_codigo = NULL,
    size = 100L,
    limite_registros = Inf,
    limite_paginas = Inf,
    pausa = 0.1,
    retomar = TRUE,
    exigir_todos_assuntos = FALSE,
    verboso = TRUE,
    max_active = 4L,
    retentar = NULL,
    cliente = NULL) {
  # Compatibilidade com chamadas anteriores que passavam cliente por posição.
  if (missing(cliente) && !"verboso" %in% names(sys.call()) &&
      (inherits(verboso, "datajud_cliente") || is.null(verboso))) {
    cliente <- verboso
    verboso <- TRUE
  }
  if (missing(cliente) && !"max_active" %in% names(sys.call()) &&
      (inherits(max_active, "datajud_cliente") || is.null(max_active))) {
    cliente <- max_active
    max_active <- 4L
  }
  if (missing(cliente) && !"retentar" %in% names(sys.call()) &&
      inherits(retentar, "datajud_cliente")) {
    cliente <- retentar
    retentar <- NULL
  }
  if (!is.null(retentar) && !isTRUE(retentar) && !isFALSE(retentar)) {
    cli::cli_abort("{.arg retentar} deve ser TRUE, FALSE ou NULL.")
  }
  max_active <- validar_limite_coleta(max_active, "max_active")
  if (!is.finite(max_active)) cli::cli_abort("{.arg max_active} deve ser finito.")
  if (!is.logical(verboso) || length(verboso) != 1L || is.na(verboso)) {
    cli::cli_abort("{.arg verboso} deve ser `TRUE` ou `FALSE`.")
  }
  if (is.null(tribunal)) {
    tribunal <- "todos"
  }
  if (!is.character(tribunal) || length(tribunal) == 0L) {
    cli::cli_abort("{.arg tribunal} deve conter uma ou mais siglas ou {.val todos}.")
  }
  tribunal <- vapply(
    tribunal, validar_tribunal_pesquisa, character(1), USE.NAMES = FALSE
  )
  limite_registros <- validar_limite_coleta(
    limite_registros,
    "limite_registros"
  )
  limite_paginas <- validar_limite_coleta(limite_paginas, "limite_paginas")
  pausa <- validar_pausa_paginacao(pausa)
  retomar <- validar_retomar_coleta(retomar)
  if (!is.null(cliente)) {
    validar_cliente(cliente)
  }

  consulta <- criar_query_datajud(
    assunto_codigo = assunto_codigo,
    classe_codigo = classe_codigo,
    orgao_codigo = orgao_codigo,
    size = size,
    exigir_todos_assuntos = exigir_todos_assuntos
  )
  consulta <- sanitizar_consulta_datajud(consulta)
  consulta_hash <- hash_consulta_coleta(consulta)

  individual <- length(tribunal) == 1L && tribunal != "TODOS"
  tribunais <- if (individual) tribunal else selecionar_tribunais_coleta(tribunal)
  progresso <- iniciar_progresso_coleta(verboso, tribunais, diretorio, size, assunto_codigo)
  if (individual) {
    return(coletar_processos_tribunal(
      tribunal, diretorio, consulta, consulta_hash,
      limite_registros, limite_paginas, pausa, retomar,
      cliente = cliente_coleta(cliente, retentar), progresso = progresso
    ))
  }

  coletar_processos_tribunais(
    tribunais, diretorio, consulta, consulta_hash,
    limite_registros, limite_paginas, pausa, retomar,
    cliente = cliente_coleta(cliente, retentar), progresso = progresso,
    max_active = min(max_active, length(tribunais))
  )
}

selecionar_tribunais_coleta <- function(tribunal) {
  catalogo <- datajud_listar_tribunais()
  if ("TODOS" %in% tribunal) {
    if (any(tribunal != "TODOS")) {
      cli::cli_abort("{.val todos} deve ser informado sozinho em {.arg tribunal}.")
    }
    return(unique(toupper(catalogo$sigla)))
  }
  urls <- vapply(tribunal, aux_retorna_endpoint, character(1), USE.NAMES = FALSE)
  toupper(catalogo$sigla[match(unique(urls), catalogo$url)])
}

coletar_processos_tribunais <- function(tribunais, diretorio, consulta,
                                       consulta_hash, limite_registros,
                                       limite_paginas, pausa, retomar, cliente,
                                       progresso, max_active) {
  diretorio <- preparar_diretorio_coleta(diretorio)
  manifesto_raiz <- file.path(diretorio, NOME_MANIFESTO_COLETA_DATAJUD)
  if (file.exists(manifesto_raiz) ||
      file.exists(paste0(manifesto_raiz, ".anterior")) ||
      length(list.files(diretorio, pattern = "^pagina-[0-9]{6,}\\.ndjson$")) > 0L) {
    abortar_coleta_datajud(
      paste0(
        "O diret\u00F3rio j\u00E1 cont\u00E9m dados de uma coleta individual. ",
        "Use outro diret\u00F3rio pai para a coleta de v\u00E1rios tribunais."
      ),
      "datajud_erro_coleta_incompativel"
    )
  }
  manifestos <- file.path(diretorio, tribunais, NOME_MANIFESTO_COLETA_DATAJUD)
  if (!retomar && any(file.exists(c(manifestos, paste0(manifestos, ".anterior"))))) {
    abortar_coleta_datajud(
      "O diret\u00F3rio j\u00E1 possui coletas. Use {.arg retomar} = TRUE ou escolha outro diret\u00F3rio.",
      "datajud_erro_coleta_incompativel"
    )
  }

  # O cliente é compartilhado e só é resolvido quando uma pesquisa é necessária.
  coletas <- stats::setNames(vector("list", length(tribunais)), tribunais)
  if (max_active > 1L) {
    coletas <- coletar_em_paralelo(
      coletas, diretorio, consulta, consulta_hash, limite_registros,
      limite_paginas, pausa, retomar, cliente, progresso, max_active
    )
  } else {
    for (indice in seq_along(tribunais)) {
      sigla <- tribunais[[indice]]
      resultado <- tryCatch(
        coletar_processos_tribunal(
          sigla, file.path(diretorio, sigla), consulta, consulta_hash,
          limite_registros, limite_paginas, pausa, retomar,
          cliente = cliente, progresso = progresso, indice = indice
        ),
        datajud_erro_coleta_interrompida = function(cnd) NULL
      )
      coletas[indice] <- list(resultado)
    }
  }

  falhas <- vapply(coletas, is.null, logical(1))
  if (any(falhas)) {
    interrompidos <- tribunais[falhas]
    abortar_coleta_datajud(
      c(
        "A coleta foi interrompida nos tribunais {.val {interrompidos}}.",
        "i" = "As p\u00E1ginas conclu\u00EDdas foram preservadas. Repita a chamada para retomar."
      ),
      "datajud_erro_coleta_interrompida"
    )
  }
  coletas
}

coletar_processos_tribunal <- function(tribunal, diretorio, consulta,
                                      consulta_hash, limite_registros,
                                      limite_paginas, pausa, retomar, cliente,
                                      progresso, indice = 1L,
                                      preparar = FALSE, evento = NULL,
                                      endpoint = aux_retorna_endpoint(tribunal)) {
  if (!is.null(progresso)) {
    cli::cli_h2("[{indice}/{progresso$total}] {.strong {tribunal}}")
  }
  concluir <- function(manifesto) {
    progresso_resultado_coleta(progresso, manifesto)
    resultado_coleta_datajud(manifesto, diretorio, caminho_manifesto)
  }
  diretorio <- preparar_diretorio_coleta(diretorio)
  caminho_manifesto <- file.path(
    diretorio,
    NOME_MANIFESTO_COLETA_DATAJUD
  )
  recuperar_manifesto_anterior(caminho_manifesto)

  if (file.exists(caminho_manifesto)) {
    if (!retomar) {
      abortar_coleta_datajud(
        paste0(
          "O diret\u00F3rio j\u00E1 possui uma coleta. Use {.arg retomar} = TRUE ",
          "ou escolha outro diret\u00F3rio."
        ),
        "datajud_erro_coleta_incompativel"
      )
    }
    if (!is.null(progresso)) {
      cli::cli_alert_info("Verificando manifesto e arquivos em disco...")
    }
    manifesto <- ler_manifesto_coleta(caminho_manifesto)
    manifesto <- validar_manifesto_coleta(
      manifesto,
      diretorio,
      tribunal,
      consulta_hash
    )
    if (!identical(manifesto$estado, "completa")) {
      manifesto <- preparar_cache_coleta(manifesto)
    }
    manifesto <- reconciliar_paginas_orfas(
      manifesto,
      diretorio,
      caminho_manifesto
    )
  } else {
    existentes <- setdiff(
      list.files(diretorio, all.files = TRUE),
      c(".", "..")
    )
    if (length(existentes) > 0L) {
      abortar_coleta_datajud(
        paste0(
          "O diret\u00F3rio n\u00E3o est\u00E1 vazio e n\u00E3o possui um manifesto ",
          "compat\u00EDvel. Use outro diret\u00F3rio."
        ),
        "datajud_erro_coleta_incompativel"
      )
    }
    manifesto <- novo_manifesto_coleta(
      tribunal,
      consulta,
      consulta_hash,
      limite_registros,
      limite_paginas,
      pausa
    )
    manifesto <- preparar_cache_coleta(manifesto)
    salvar_manifesto_coleta(manifesto, caminho_manifesto)
  }

  if (!is.null(progresso)) {
    progresso$anteriores <- progresso$anteriores + manifesto$contagens$registros
    if (identical(manifesto$estado, "completa")) {
      cli::cli_alert_info("Coleta j\u00E1 completa em disco. Nenhuma consulta necess\u00E1ria.")
    } else if (manifesto$contagens$paginas > 0L) {
      existentes <- numero_coleta(manifesto$contagens$registros)
      cli::cli_alert_info("Retomada  |  Processos j\u00E1 gravados: {existentes}")
    }
  }
  manifesto$limites <- list(
    registros = limite_registros,
    paginas = limite_paginas,
    pausa_segundos = pausa
  )
  if (identical(manifesto$estado, "completa")) {
    return(concluir(manifesto))
  }
  if (manifesto$contagens$registros >= limite_registros) {
    manifesto <- finalizar_manifesto_coleta(
      manifesto,
      "limite_registros",
      "limite_registros",
      caminho_manifesto
    )
    return(concluir(manifesto))
  }
  if (manifesto$contagens$paginas >= limite_paginas) {
    manifesto <- finalizar_manifesto_coleta(
      manifesto,
      "limite_paginas",
      "limite_paginas",
      caminho_manifesto
    )
    return(concluir(manifesto))
  }

  if (preparar) return(NULL)
  if (!is.null(evento)) evento("inicio", manifesto$contagens$registros)
  force(cliente)
  ids_pagina_anterior <- ids_ultima_pagina_coleta(manifesto, diretorio)
  repeat {
    numero <- sum(length(manifesto$paginas), 1L)
    cursor_utilizado <- manifesto$proximo_cursor
    consulta_pagina <- consulta
    if (!is.null(cursor_utilizado)) {
      consulta_pagina$search_after <- I(cursor_utilizado)
    }
    if (manifesto$contagens$requisicoes > 0L ||
        manifesto$contagens$paginas > 0L) {
      if (!is.null(progresso) && pausa >= 1) {
        cli::cli_alert_info("Aguardando {pausa} s antes da pr\u00F3xima consulta...")
      }
      aguardar_proxima_pagina(pausa)
    }
    if (!is.null(progresso)) {
      hora <- format(Sys.time(), "%H:%M:%S")
      cli::cli_alert_info("{.subtle {hora}}  {tribunal}  |  Buscando p\u00E1gina {.strong {numero}}...")
    }

    manifesto$estado <- "em_andamento"
    manifesto$falha <- NULL
    manifesto$pagina_em_processamento <- numero
    manifesto$atualizado_em <- agora_coleta_datajud()
    salvar_manifesto_coleta(manifesto, caminho_manifesto)

    espera <- 10
    repeat {
      if (!is.null(evento)) evento("busca", numero)
      tentativa <- tryCatch(
        executar_pesquisa_datajud(
          tribunal = tribunal, consulta = consulta_pagina, cliente = cliente,
          pagina = numero, coleta = TRUE, endpoint = endpoint
        ),
        error = identity
      )
      if (!inherits(tentativa, "datajud_erro_http") ||
          !isTRUE(cliente$retentar) || !isTRUE(tentativa$transitorio)) break

      segundos <- max(espera, tentativa$espera, na.rm = TRUE)
      motivo <- if (!is.null(tentativa$status)) {
        paste("HTTP", tentativa$status)
      } else if (inherits(tentativa, "datajud_erro_conteudo")) {
        "Timeout da pesquisa"
      } else {
        "Falha de conex\u00E3o"
      }
      aviso <- paste0(motivo, ". Nova tentativa da p\u00E1gina ", numero, " em ", segundos, " s.")
      if (!is.null(evento)) evento("espera", aviso)
      if (!is.null(progresso)) cli::cli_alert_warning("{tribunal} | {aviso}")
      aguardar_proxima_pagina(segundos)
      espera <- min(300, espera * 2)
    }
    if (inherits(tentativa, "condition")) {
      manifesto <- registrar_falha_coleta(
        manifesto,
        caminho_manifesto,
        numero,
        tentativa,
        cliente
      )
      progresso_resultado_coleta(progresso, manifesto)
      abortar_coleta_datajud(
        paste0(
          "A coleta foi interrompida na p\u00E1gina ", numero,
          ". As p\u00E1ginas conclu\u00EDdas foram preservadas em ", diretorio, "."
        ),
        "datajud_erro_coleta_interrompida",
        parent = tentativa
      )
    }

    resultado <- tentativa
    tentativa <- NULL
    manifesto$contagens$requisicoes <- sum(manifesto$contagens$requisicoes, 1L)
    if (length(resultado$hits) == 0L) {
      manifesto["proximo_cursor"] <- list(NULL)
      if (!is.null(progresso)) cli::cli_alert_info("P\u00E1gina vazia. Fim dos resultados.")
      manifesto$pagina_terminal_vazia <- numero
      manifesto <- finalizar_manifesto_coleta(
        manifesto,
        "completa",
        "pagina_vazia",
        caminho_manifesto
      )
      return(concluir(manifesto))
    }

    restantes <- limite_registros - manifesto$contagens$registros
    quantidade <- min(length(resultado$hits), restantes)
    hits <- resultado$hits[seq_len(quantidade)]
    ids_pagina_atual <- extrair_ids_hits(hits)
    if (length(intersect(ids_pagina_anterior, ids_pagina_atual)) > 0L) {
      erro_ids <- rlang::error_cnd(
        "datajud_erro_paginacao",
        message = paste0(
          "A p\u00E1gina recebida repetiu processo da p\u00E1gina anterior. ",
          "A coleta foi interrompida para evitar duplica\u00E7\u00E3o."
        )
      )
      manifesto <- registrar_falha_coleta(
        manifesto,
        caminho_manifesto,
        numero,
        erro_ids,
        cliente
      )
      progresso_resultado_coleta(progresso, manifesto)
      abortar_coleta_datajud(
        conditionMessage(erro_ids),
        "datajud_erro_coleta_interrompida",
        parent = erro_ids
      )
    }
    proximo_cursor <- extrair_cursor_resultado(hits[[length(hits)]])
    if (cursor_ja_gravado(proximo_cursor, manifesto)) {
      erro_cursor <- rlang::error_cnd(
        "datajud_erro_paginacao",
        message = paste0(
          "A API retornou um cursor j\u00E1 gravado. A coleta foi interrompida ",
          "para evitar um ciclo de pagina\u00E7\u00E3o."
        )
      )
      manifesto <- registrar_falha_coleta(
        manifesto,
        caminho_manifesto,
        numero,
        erro_cursor,
        cliente
      )
      progresso_resultado_coleta(progresso, manifesto)
      abortar_coleta_datajud(
        conditionMessage(erro_cursor),
        "datajud_erro_coleta_interrompida",
        parent = erro_cursor
      )
    }

    arquivo <- nome_arquivo_pagina(numero)
    caminho_pagina <- file.path(diretorio, arquivo)
    if (!is.null(progresso)) {
      cli::cli_alert_info("Recebidos: {length(resultado$hits)}  |  Gravando {quantidade} em disco...")
    }
    if (!is.null(evento)) evento("grava", quantidade)
    checksum <- tryCatch(
      escrever_pagina_ndjson(hits, caminho_pagina, resultado$corpo_http),
      error = identity
    )
    if (inherits(checksum, "condition")) {
      manifesto <- registrar_falha_coleta(
        manifesto,
        caminho_manifesto,
        numero,
        checksum,
        cliente
      )
      progresso_resultado_coleta(progresso, manifesto)
      abortar_coleta_datajud(
        paste0("A grava\u00E7\u00E3o da p\u00E1gina ", numero, " falhou."),
        "datajud_erro_coleta_interrompida",
        parent = checksum
      )
    }
    pagina <- metadados_pagina_coleta(
      numero = numero,
      arquivo = arquivo,
      hits = hits,
      cursor_utilizado = cursor_utilizado,
      proximo_cursor = proximo_cursor,
      checksum = checksum,
      recuperada = FALSE,
      total_valor = resultado$metadados$total_valor,
      total_relacao = resultado$metadados$total_relacao
    )
    manifesto <- registrar_pagina_coleta(manifesto, pagina)
    manifesto$pagina_em_processamento <- NULL
    manifesto$atualizado_em <- agora_coleta_datajud()

    atingiu_total <- identical(resultado$metadados$total_relacao, "eq") &&
      manifesto$contagens$registros >= resultado$metadados$total_valor
    if (atingiu_total) {
      manifesto["proximo_cursor"] <- list(NULL)
      manifesto <- finalizar_manifesto_coleta(
        manifesto, "completa", "total_informado", caminho_manifesto
      )
    } else if (manifesto$contagens$registros >= limite_registros) {
      manifesto <- finalizar_manifesto_coleta(
        manifesto, "limite_registros", "limite_registros", caminho_manifesto
      )
    } else if (manifesto$contagens$paginas >= limite_paginas) {
      manifesto <- finalizar_manifesto_coleta(
        manifesto, "limite_paginas", "limite_paginas", caminho_manifesto
      )
    } else {
      salvar_manifesto_coleta(manifesto, caminho_manifesto)
    }
    if (!is.null(evento)) evento("pagina", list(
      registros = manifesto$contagens$registros, pagina = pagina
    ))
    progresso_pagina_coleta(progresso, manifesto, pagina)
    if (manifesto$estado != "em_andamento") return(concluir(manifesto))
    ids_pagina_anterior <- ids_pagina_atual
    resultado <- NULL
    hits <- NULL
  }
}

cliente_coleta <- function(cliente, retentar) {
  cliente <- resolver_cliente_datajud(cliente)
  cliente$retentar <- if (is.null(retentar)) cliente$max_tentativas > 1 else retentar
  cliente
}
