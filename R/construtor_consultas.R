# Construtor puro das consultas Elasticsearch enviadas ao Datajud.

validar_codigos_consulta <- function(codigos, argumento) {
  if (is.null(codigos)) {
    return(NULL)
  }

  valido <- is.numeric(codigos) &&
    !is.complex(codigos) &&
    !is.object(codigos) &&
    length(codigos) > 0L &&
    all(is.finite(codigos)) &&
    all(codigos > 0) &&
    all(codigos == floor(codigos))

  if (!valido) {
    cli::cli_abort(
      "{.arg {argumento}} deve conter um ou mais c\u00F3digos inteiros positivos."
    )
  }

  unique(unname(codigos))
}

validar_size_consulta <- function(size) {
  valido <- is.numeric(size) &&
    !is.complex(size) &&
    !is.object(size) &&
    length(size) == 1L &&
    is.finite(size) &&
    size == floor(size) &&
    size >= 1 &&
    size <= 10000

  if (!valido) {
    cli::cli_abort("{.arg size} deve ser um inteiro entre 1 e 10000.")
  }

  as.integer(size)
}

validar_ordenacao_consulta <- function(ordenacao) {
  campos <- c("@timestamp", "id.keyword")
  valido <- is.character(ordenacao) &&
    length(ordenacao) == length(campos) &&
    !anyNA(ordenacao) &&
    identical(unname(ordenacao), campos)

  if (!valido) {
    cli::cli_abort(
      "{.arg ordenacao} deve ser {.val @timestamp} seguido de {.val id.keyword}."
    )
  }

  unname(ordenacao)
}

filtro_terms_datajud <- function(campo, valores) {
  list(terms = stats::setNames(list(I(valores)), campo))
}

validar_textos_consulta <- function(valores, argumento) {
  if (is.null(valores)) return(NULL)

  if (!is.character(valores) || length(valores) == 0L || anyNA(valores) ||
      any(!nzchar(trimws(valores)))) {
    cli::cli_abort("{.arg {argumento}} deve conter um ou mais textos n\u00e3o vazios.")
  }

  unique(unname(trimws(valores)))
}

validar_data_ajuizamento <- function(valor, argumento) {
  if (is.null(valor)) return(NULL)

  data <- as.Date(NA_character_)
  if (length(valor) == 1L && inherits(valor, "Date") &&
      is.finite(unclass(valor)) && unclass(valor) == floor(unclass(valor))) {
    data <- valor
  } else if (is.character(valor) && length(valor) == 1L && !is.na(valor) &&
             grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", valor)) {
    data <- as.Date(valor, format = "%Y-%m-%d")
  }
  if (is.na(data)) {
    cli::cli_abort("{.arg {argumento}} deve ser uma data v\u00e1lida no formato AAAA-MM-DD.")
  }

  data
}

filtro_ajuizamento_datajud <- function(ajuizamento_de, ajuizamento_ate) {
  inicio <- validar_data_ajuizamento(ajuizamento_de, "ajuizamento_de")
  fim <- validar_data_ajuizamento(ajuizamento_ate, "ajuizamento_ate")
  if (is.null(inicio) && is.null(fim)) return(NULL)

  if (!is.null(inicio) && !is.null(fim) && inicio > fim) {
    cli::cli_abort("{.arg ajuizamento_de} deve ser anterior ou igual a {.arg ajuizamento_ate}.")
  }

  limites <- list()
  if (!is.null(inicio)) limites$gte <- format(inicio, "%Y-%m-%dT00:00:00Z")
  if (!is.null(fim)) limites$lt <- format(fim + 1L, "%Y-%m-%dT00:00:00Z")
  list(range = list(dataAjuizamento = limites))
}

validar_exigir_todos <- function(valor, argumento) {
  if (!is.logical(valor) || length(valor) != 1L || is.na(valor)) {
    cli::cli_abort("{.arg {argumento}} deve ser `TRUE` ou `FALSE`.")
  }

  valor
}

normalizar_cursor_datajud <- function(cursor) {
  if (is.null(cursor)) {
    return(NULL)
  }

  valores <- if (is.list(cursor)) {
    unname(unclass(cursor))
  } else if (is.atomic(cursor)) {
    as.list(unname(cursor))
  } else {
    list()
  }
  timestamp_valido <- length(valores) == 2L &&
    is.numeric(valores[[1]]) &&
    !is.complex(valores[[1]]) &&
    !is.object(valores[[1]]) &&
    length(valores[[1]]) == 1L &&
    is.finite(valores[[1]])
  id_valido <- length(valores) == 2L &&
    is.character(valores[[2]]) &&
    length(valores[[2]]) == 1L &&
    !is.na(valores[[2]]) &&
    nzchar(valores[[2]])

  if (!timestamp_valido || !id_valido) {
    cli::cli_abort(
      paste0(
        "{.arg cursor} deve conter exatamente dois valores: ",
        "o timestamp num\u00E9rico e o id textual do \u00FAltimo resultado."
      )
    )
  }

  valores
}

#' Criar uma consulta estruturada para a API Pública do Datajud
#'
#' Construtor interno e puro. Códigos dentro de uma categoria são
#' combinados com OR; categorias diferentes são combinadas com AND.
#'
#' @param assunto_codigo,orgao_codigo Vetores numéricos de códigos inteiros
#'   positivos.
#' @param classe_codigo Código numérico único de classe processual.
#' @param size Quantidade de resultados, entre 1 e 10.000.
#' @param cursor Cursor `search_after` com o timestamp numérico e o `id`
#'   textual devolvidos pela ordenação composta.
#' @param ordenacao Campos de ordenação estável confirmados no contrato.
#' @param exigir_todos_assuntos Se `TRUE`, cria um filtro para cada assunto.
#' @param ajuizamento_de,ajuizamento_ate Limites opcionais, inclusivos, da data
#'   de ajuizamento em UTC. Aceitam `Date` ou texto `AAAA-MM-DD`.
#' @param grau Códigos opcionais de grau de jurisdição, por exemplo `"G1"`.
#'   Vários códigos são combinados com OR.
#' @param campos Vetor opcional de campos de `_source` a retornar. Inclui `id`
#'   automaticamente. Por padrão, retorna a fonte completa.
#'
#' @return Lista pronta para serialização JSON.
#' @keywords internal
criar_query_datajud <- function(
    assunto_codigo = NULL,
    classe_codigo = NULL,
    orgao_codigo = NULL,
    size = 100L,
    cursor = NULL,
    ordenacao = c("@timestamp", "id.keyword"),
    exigir_todos_assuntos = FALSE,
    ajuizamento_de = NULL,
    ajuizamento_ate = NULL,
    grau = NULL,
    campos = NULL) {
  assunto_codigo <- validar_codigos_consulta(
    assunto_codigo,
    "assunto_codigo"
  )
  classe_codigo <- validar_codigos_consulta(classe_codigo, "classe_codigo")
  orgao_codigo <- validar_codigos_consulta(orgao_codigo, "orgao_codigo")
  if (!is.null(classe_codigo) && length(classe_codigo) != 1L) {
    cli::cli_abort("{.arg classe_codigo} deve conter um \u00FAnico c\u00F3digo.")
  }
  size <- validar_size_consulta(size)
  ordenacao <- validar_ordenacao_consulta(ordenacao)
  cursor <- normalizar_cursor_datajud(cursor)

  exigir_todos_assuntos <- validar_exigir_todos(
    exigir_todos_assuntos,
    "exigir_todos_assuntos"
  )
  grau <- unique(toupper(validar_textos_consulta(grau, "grau")))
  campos <- validar_textos_consulta(campos, "campos")
  ajuizamento <- filtro_ajuizamento_datajud(ajuizamento_de, ajuizamento_ate)

  if (all(vapply(
    list(assunto_codigo, classe_codigo, orgao_codigo),
    is.null,
    logical(1)
  ))) {
    cli::cli_abort("Informe ao menos um filtro de assunto, classe ou \u00F3rg\u00E3o.")
  }

  filtros <- list()
  if (!is.null(assunto_codigo)) {
    if (exigir_todos_assuntos) {
      filtros_assunto <- lapply(
        assunto_codigo,
        function(codigo) filtro_terms_datajud("assuntos.codigo", codigo)
      )
      filtros <- append(filtros, filtros_assunto)
    } else {
      filtros <- append(
        filtros,
        list(filtro_terms_datajud("assuntos.codigo", assunto_codigo))
      )
    }
  }
  if (!is.null(classe_codigo)) {
    filtros <- append(
      filtros,
      list(filtro_terms_datajud("classe.codigo", classe_codigo))
    )
  }
  if (!is.null(orgao_codigo)) {
    filtros <- append(
      filtros,
      list(filtro_terms_datajud("orgaoJulgador.codigo", orgao_codigo))
    )
  }

  if (length(grau) > 0L) {
    filtros <- append(filtros, list(filtro_terms_datajud("grau.keyword", grau)))
  }
  if (!is.null(ajuizamento)) filtros <- append(filtros, list(ajuizamento))

  consulta <- list(
    size = size,
    query = list(bool = list(filter = filtros)),
    sort = lapply(
      ordenacao,
      function(campo) stats::setNames(list(list(order = "asc")), campo)
    )
  )

  if (!is.null(cursor)) {
    consulta$search_after <- I(unname(cursor))
  }
  if (!is.null(campos)) consulta[["_source"]] <- I(unique(c("id", campos)))

  consulta
}
