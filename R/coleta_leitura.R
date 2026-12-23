# Abertura, impressão e leitura seletiva de coletas em disco.

validar_datajud_coleta <- function(x) {
  campos <- c(
    "diretorio", "manifesto", "arquivos", "consulta", "paginas", "metadados"
  )
  metadados <- c(
    "tribunal", "versao_esquema", "estado", "registros", "paginas",
    "requisicoes", "proximo_cursor", "falha", "criado_em", "atualizado_em"
  )
  if (!inherits(x, "datajud_coleta") ||
      !is.list(x) ||
      !all(campos %in% names(x)) ||
      !is.list(x$paginas) ||
      !is.list(x$metadados) ||
      !all(metadados %in% names(x$metadados))) {
    abortar_coleta_datajud(
      "O objeto `datajud_coleta` \u00E9 inv\u00E1lido.",
      "datajud_erro_coleta_integridade"
    )
  }
  if ("hits" %in% names(x) ||
      length(x$arquivos) != length(x$paginas) ||
      !is.numeric(x$metadados$paginas) ||
      !isTRUE(x$metadados$paginas == length(x$paginas))) {
    abortar_coleta_datajud(
      "As p\u00E1ginas do objeto `datajud_coleta` s\u00E3o incompat\u00EDveis.",
      "datajud_erro_coleta_integridade"
    )
  }
  if (!identical(sanitizar_consulta_datajud(x$consulta), x$consulta)) {
    abortar_coleta_datajud(
      "A coleta cont\u00E9m dados sens\u00EDveis em sua consulta.",
      "datajud_erro_coleta_integridade"
    )
  }
  invisible(x)
}

validar_numero_pagina_coleta <- function(pagina, total) {
  valido <- is.numeric(pagina) &&
    !is.complex(pagina) &&
    length(pagina) == 1L &&
    is.finite(pagina) &&
    pagina >= 1 &&
    pagina == floor(pagina)
  if (!valido) {
    cli::cli_abort("{.arg pagina} deve ser um inteiro positivo.")
  }
  if (pagina > total) {
    cli::cli_abort(
      paste0(
        "A coleta possui {total} p\u00E1gina{?s}; ",
        "a p\u00E1gina {pagina} n\u00E3o existe."
      ),
      class = "datajud_erro_coleta_pagina"
    )
  }
  if (pagina <= .Machine$integer.max) as.integer(pagina) else as.numeric(pagina)
}

datajud_abrir_coleta <- function(diretorio) {
  valido <- is.character(diretorio) &&
    length(diretorio) == 1L &&
    !is.na(diretorio) &&
    nzchar(trimws(diretorio))
  if (!valido || !dir.exists(diretorio)) {
    cli::cli_abort(
      "{.arg diretorio} deve indicar uma coleta existente."
    )
  }
  diretorio <- normalizePath(diretorio, winslash = "/", mustWork = TRUE)
  caminho_manifesto <- file.path(
    diretorio,
    NOME_MANIFESTO_COLETA_DATAJUD
  )
  if (!file.exists(caminho_manifesto)) {
    if (!file.exists(paste0(caminho_manifesto, ".anterior"))) {
      siglas <- toupper(datajud_listar_tribunais()$sigla)
      diretorios <- file.path(diretorio, siglas)
      existentes <- file.exists(file.path(diretorios, NOME_MANIFESTO_COLETA_DATAJUD))
      if (any(existentes)) {
        coletas <- stats::setNames(
          lapply(diretorios[existentes], datajud_abrir_coleta),
          siglas[existentes]
        )
        tribunais <- vapply(coletas, function(coleta) coleta$metadados$tribunal,
          character(1), USE.NAMES = FALSE)
        if (!identical(tribunais, siglas[existentes])) {
          abortar_coleta_datajud(
            "O manifesto de um subdiret\u00F3rio indica um tribunal diferente da sua sigla.",
            "datajud_erro_coleta_integridade"
          )
        }
        return(coletas)
      }
    }
    abortar_coleta_datajud(
      paste0(
        "O diret\u00F3rio n\u00E3o cont\u00E9m o arquivo ",
        "{.file manifesto.json}."
      ),
      "datajud_erro_coleta_integridade"
    )
  }
  manifesto <- ler_manifesto_coleta(caminho_manifesto)
  tribunal <- tryCatch(
    validar_tribunal_pesquisa(manifesto$tribunal),
    error = function(cnd) {
      abortar_coleta_datajud(
        "O manifesto cont\u00E9m um tribunal inv\u00E1lido.",
        "datajud_erro_coleta_integridade",
        parent = cnd
      )
    }
  )
  manifesto <- validar_manifesto_coleta(
    manifesto,
    diretorio,
    tribunal,
    manifesto$consulta_hash,
    verificar_checksums = FALSE
  )
  orfaos <- listar_paginas_orfas(manifesto, diretorio)
  if (length(orfaos) > 0L) {
    abortar_coleta_datajud(
      paste0(
        "A coleta cont\u00E9m p\u00E1gina NDJSON n\u00E3o registrada no manifesto. ",
        "Retome-a com {.fun datajud_baixar} antes de abri-la."
      ),
      "datajud_erro_coleta_integridade"
    )
  }
  resultado_coleta_datajud(manifesto, diretorio, caminho_manifesto)
}

datajud_ler_pagina <- function(coleta, pagina) {
  validar_datajud_coleta(coleta)
  pagina <- validar_numero_pagina_coleta(pagina, length(coleta$paginas))
  metadados_pagina <- coleta$paginas[[pagina]]
  caminho <- validar_checksum_pagina(
    metadados_pagina,
    coleta$diretorio
  )
  hits <- ler_pagina_ndjson(caminho)
  ids <- extrair_ids_hits(hits)

  consistente <- identical(
    as.integer(length(hits)),
    as.integer(metadados_pagina$registros)
  ) &&
    identical(ids[[1]], metadados_pagina$primeiro_id) &&
    identical(ids[[length(ids)]], metadados_pagina$ultimo_id) &&
    identical(
      extrair_cursor_resultado(hits[[length(hits)]]),
      normalizar_cursor_manifesto(
        metadados_pagina$proximo_cursor,
        paste0("p\u00E1gina ", pagina)
      )
    )
  if (!consistente) {
    abortar_coleta_datajud(
      paste0(
        "O conte\u00FAdo da p\u00E1gina n\u00E3o corresponde aos metadados ",
        "do manifesto."
      ),
      "datajud_erro_coleta_integridade"
    )
  }

  consulta <- coleta$consulta
  cursor_utilizado <- normalizar_cursor_manifesto(
    metadados_pagina$cursor_utilizado,
    paste0("p\u00E1gina ", pagina)
  )
  if (!is.null(cursor_utilizado)) {
    consulta$search_after <- I(cursor_utilizado)
  }
  total_valor <- metadados_pagina$total_valor
  total_relacao <- metadados_pagina$total_relacao
  if (!is.numeric(total_valor) || length(total_valor) != 1L ||
      !is.finite(total_valor) || total_valor < 0) {
    total_valor <- coleta$metadados$registros
    total_relacao <- if (identical(coleta$metadados$estado, "completa")) {
      "eq"
    } else {
      "gte"
    }
  }

  construir_datajud_resultado(
    hits = hits,
    consulta = consulta,
    metadados = list(
      tribunal = coleta$metadados$tribunal,
      total_valor = total_valor,
      total_relacao = total_relacao,
      quantidade_recebida = length(hits),
      pagina = pagina,
      cursor_utilizado = cursor_utilizado,
      proximo_cursor = metadados_pagina$proximo_cursor,
      origem = "coleta",
      arquivo = caminho
    )
  )
}

#' @export
print.datajud_coleta <- function(x, ...) {
  validar_datajud_coleta(x)
  cli::cli_text("<datajud_coleta>")
  cli::cli_text(
    "Tribunal: {x$metadados$tribunal} | Estado: {x$metadados$estado}"
  )
  cli::cli_text(
    "P\u00E1ginas: {x$metadados$paginas} | Registros: {x$metadados$registros}"
  )
  cli::cli_text("Diret\u00F3rio: {x$diretorio}")
  invisible(x)
}
