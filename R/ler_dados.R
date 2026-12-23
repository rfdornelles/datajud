## Funções auxiliares e de alto nível para leitura dos dados do Datajud

normalizar_base_leitura <- function(base) {
  if (inherits(base, "datajud_resultado")) {
    validar_datajud_resultado(base)
    return(base$hits)
  }
  if (inherits(base, "datajud_coleta")) {
    cli::cli_abort(c(
      "Uma coleta completa n\u00E3o \u00E9 materializada implicitamente.",
      "i" = paste0(
        "Use {.fun datajud_ler_pagina} e forne\u00E7a a p\u00E1gina ao leitor."
      )
    ))
  }
  if (is.null(base)) return(list())
  if (!is.list(base)) {
    cli::cli_abort(
      "{.arg base} deve ser uma lista ou um objeto `datajud_resultado`."
    )
  }
  Filter(Negate(is.null), base)
}

# Extração por coluna, sem criar um data frame por campo ou movimento.
campo_texto <- function(itens, nome) {
  vapply(itens, function(x) {
    v <- x[[nome]]
    if (!length(v)) NA_character_ else as.character(v[[1L]])
  }, character(1), USE.NAMES = FALSE)
}

campo_codigo <- function(itens, nome) {
  valores <- lapply(itens, `[[`, nome)
  if (!length(valores)) return(integer())
  # O mesmo campo pode chegar como inteiro em uma página e texto em outra.
  x <- unlist(lapply(valores, function(v) if (!length(v)) NA_integer_ else v[[1L]]),
              use.names = FALSE)
  if (is.numeric(x)) return(x)
  texto <- trimws(as.character(x))
  numeros <- suppressWarnings(as.numeric(texto))
  invalidos <- !is.na(texto) & nzchar(texto) & !is.finite(numeros)
  if (any(invalidos)) {
    cli::cli_warn("Valores de {nome} sem convers\\u00e3o num\\u00e9rica: {sum(invalidos)}. Usando NA. Consulte tipo = 'bruto'.")
  }
  numeros[!is.finite(numeros)] <- NA_real_
  numeros
}

fontes_leitura <- function(base) {
  fontes <- lapply(normalizar_base_leitura(base), `[[`, "_source")
  ids <- campo_texto(fontes, "id")
  if (anyNA(ids) || any(!nzchar(ids))) {
    rlang::abort("O campo id \u00e9 obrigat\u00f3rio para identificar o processo.")
  }
  fontes
}

datas_utc <- function(valores) {
  if (!length(valores) || all(is.na(valores))) {
    return(as.POSIXct(rep(NA_real_, length(valores)), origin = "1970-01-01", tz = "UTC"))
  }
  valores <- trimws(valores)
  valores[valores == ""] <- NA_character_
  datas <- suppressWarnings(lubridate::as_datetime(valores, tz = "UTC"))
  pendentes <- is.na(datas) & !is.na(valores)
  if (any(pendentes)) {
    datas[pendentes] <- lubridate::parse_date_time(
      valores[pendentes], orders = c("YmdHMS", "Ymd", "dmYHMS", "dmY"),
      tz = "UTC", quiet = TRUE
    )
    falhas <- sum(is.na(datas) & pendentes)
    if (falhas) cli::cli_warn("Datas sem convers\u00e3o: {falhas}. Usando NA. Consulte tipo = 'bruto'.")
  }
  datas
}

tabela_assuntos <- function(x) {
  tibble::new_tibble(list(codigo = campo_codigo(x, "codigo"),
                          nome = campo_texto(x, "nome")), nrow = length(x))
}

resumir_assuntos <- function(x) {
  if (!nrow(x)) return(NA_character_)
  paste0(x$codigo, " / ", x$nome, collapse = " | ")
}

datajud_desaninhar_assuntos <- function(dados) {
  if (!is.data.frame(dados) || !all(c("id", "assuntos") %in% names(dados))) {
    cli::cli_abort("dados deve conter as colunas id e assuntos.")
  }
  quantidades <- vapply(dados$assuntos, nrow, integer(1))
  assuntos <- dplyr::bind_rows(tabela_assuntos(list()), dados$assuntos)
  tibble::tibble(id = rep(dados$id, quantidades), codigo = assuntos$codigo, nome = assuntos$nome)
}

datajud_ler_processo <- function(base) {
  x <- fontes_leitura(base)
  assuntos <- lapply(x, function(f) tabela_assuntos(f[["assuntos"]]))
  orgaos <- lapply(x, `[[`, "orgaoJulgador")
  classes <- lapply(x, `[[`, "classe")
  tabela <- tibble::new_tibble(list(
    id = campo_texto(x, "id"),
    tribunal = campo_texto(x, "tribunal"),
    numero_processo = campo_texto(x, "numeroProcesso"),
    data_ajuizamento = datas_utc(campo_texto(x, "dataAjuizamento")),
    data_atualizacao = datas_utc(campo_texto(x, "dataHoraUltimaAtualizacao")),
    grau = campo_texto(x, "grau"),
    nivel_sigilo = campo_codigo(x, "nivelSigilo"),
    formato = campo_texto(lapply(x, `[[`, "formato"), "nome"),
    sistema = campo_texto(lapply(x, `[[`, "sistema"), "nome"),
    classe_tpu = campo_codigo(classes, "codigo"),
    classe_nome = campo_texto(classes, "nome"),
    assuntos = assuntos,
    assuntos_resumo = vapply(assuntos, resumir_assuntos, character(1), USE.NAMES = FALSE),
    orgao_julgador_codigo = campo_codigo(orgaos, "codigo"),
    orgao_julgador_nome = campo_texto(orgaos, "nome"),
    orgao_julgador_ibge = campo_codigo(orgaos, "codigoMunicipioIBGE")
  ), nrow = length(x))
  tabela[!duplicated(tabela$id), ]
}

primeiro_objeto <- function(x) {
  if (!length(x) || !is.null(names(x))) x else x[[1L]]
}

datajud_ler_movimentacoes <- function(base) {
  x <- fontes_leitura(base)
  grupos <- lapply(x, `[[`, "movimentos")
  indice <- rep(seq_along(x), lengths(grupos))
  mov <- unlist(grupos, recursive = FALSE, use.names = FALSE)
  complementos <- lapply(mov, function(m) primeiro_objeto(m[["complementosTabelados"]]))
  orgaos <- lapply(mov, function(m) primeiro_objeto(m[["orgaoJulgador"]]))
  tabela <- tibble::new_tibble(list(
    id = campo_texto(x, "id")[indice],
    tribunal = campo_texto(x, "tribunal")[indice],
    numero_processo = campo_texto(x, "numeroProcesso")[indice],
    datahora_movimento = datas_utc(campo_texto(mov, "dataHora")),
    codigo_tpu = campo_codigo(mov, "codigo"),
    nome_movimento = campo_texto(mov, "nome"),
    codigo_tabelado = campo_codigo(complementos, "codigo"),
    descricao_tabelado = campo_texto(complementos, "descricao"),
    valor_tabelado = campo_texto(complementos, "valor"),
    nome_tabelado = campo_texto(complementos, "nome"),
    codigo_orgao_julgador = campo_codigo(orgaos, "codigoOrgao"),
    nome_orgao_julgador = campo_texto(orgaos, "nomeOrgao")
  ), nrow = length(indice))
  ordem <- order(indice, as.numeric(tabela$datahora_movimento), method = "radix")
  dplyr::distinct(tabela[ordem, ])
}
