# Seleção local de tribunais por ramo da Justiça.

grupos_tribunais_datajud <- function() {
  list(
    todos = unique(catalogo_local("tribunais")$tipo),
    justica_comum = c("Estadual", "Federal"),
    estadual = "Estadual",
    federal = "Federal",
    eleitoral = "Eleitoral",
    superiores = "Superior",
    trabalho = "Trabalhista",
    militar_estadual = "Militar Estadual"
  )
}

datajud_listar_tribunais <- function(grupo = "todos") {
  grupos <- grupos_tribunais_datajud()
  valido <- is.character(grupo) &&
    length(grupo) > 0L &&
    !anyNA(grupo) &&
    all(nzchar(grupo))

  if (!valido) {
    cli::cli_abort("{.arg grupo} deve conter um ou mais nomes de grupos.")
  }

  desconhecidos <- setdiff(grupo, names(grupos))
  if (length(desconhecidos) > 0L) {
    cli::cli_abort(
      "Grupo{?s} desconhecido{?s}: {.val {desconhecidos}}.",
      class = "datajud_erro_grupo_tribunal"
    )
  }
  if ("todos" %in% grupo && length(unique(grupo)) > 1L) {
    cli::cli_abort("{.val todos} n\u00E3o pode ser combinado com outro grupo.")
  }

  tipos <- unique(unlist(grupos[unique(grupo)], use.names = FALSE))
  catalogo_local("tribunais") |>
    dplyr::filter(.data$tipo %in% tipos) |>
    tibble::as_tibble()
}
