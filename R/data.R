# As bases são privadas e carregadas sob demanda. Apenas as duas operações
# principais entram na lista de sugestões de datajud::.
catalogo_local <- local({
  bases <- new.env(parent = emptyenv())
  function(nome) {
    if (!exists(nome, bases, inherits = FALSE)) {
      arquivo <- system.file("catalogos", paste0(nome, ".rda"),
                             package = "datajud", mustWork = TRUE)
      load(arquivo, envir = bases)
    }
    bases[[nome]]
  }
})

ler_catalogo <- function(catalogo, busca, ativos, codigo_pai, limite) {
  catalogo <- match.arg(catalogo, c("assuntos", "classes", "tribunais"))
  if (catalogo == "tribunais") {
    tabela <- datajud_listar_tribunais()
    if (is.null(busca)) return(tabela)
    termo <- normalizar_busca_tpu(busca)
    if (termo %in% names(grupos_tribunais_datajud())) return(datajud_listar_tribunais(termo))
    texto <- normalizar_busca_tpu(paste(tabela$sigla, tabela$tribunal))
    return(tabela[grepl(termo, texto, fixed = TRUE), ])
  }
  base <- catalogo_local(paste0("datajud_", catalogo))
  x <- buscar_tpu(base, busca, ativos, codigo_pai, limite)
  x$nome_pai <- base$nome[match(x$codigo_pai, base$codigo)]
  x
}

resolver_tpu <- function(valor, catalogo) {
  if (!is.character(valor)) return(valor)
  if (!length(valor) || anyNA(valor) || any(!nzchar(trimws(valor)))) {
    cli::cli_abort("Informe um nome ou c\u00f3digo de {catalogo}.")
  }
  vapply(valor, function(termo) {
    if (grepl("^[0-9]+$", termo)) return(as.numeric(termo))
    x <- ler_catalogo(catalogo, termo, TRUE, NULL, Inf)
    exatos <- which(normalizar_busca_tpu(x$nome) == normalizar_busca_tpu(termo))
    if (length(exatos) == 1L) return(x$codigo[exatos])
    if (length(exatos)) x <- x[exatos, ]
    opcoes <- utils::head(paste(x$codigo, x$nome, x$nome_pai, sep = " - "), 10L)
    cli::cli_abort(c(
      "Informe um c\u00f3digo de {catalogo}. O termo {.val {termo}} n\u00e3o identifica um item \u00fanico.",
      if (nrow(x)) stats::setNames(opcoes, rep("*", length(opcoes))),
      "i" = "Veja datajud_ler(catalogo = {.val {catalogo}}, busca = {.val {termo}})."
    ))
  }, numeric(1), USE.NAMES = FALSE)
}

resolver_siglas <- function(tribunal) {
  if (is.null(tribunal)) {
    cli::cli_abort(c("Escolha um tribunal ou grupo antes de baixar.",
      "i" = 'Use tribunal = "TJMG", "estadual" ou "todos".',
      "i" = 'Veja datajud_ler(catalogo = "tribunais").'))
  }
  if (!is.character(tribunal) || !length(tribunal) || anyNA(tribunal)) {
    cli::cli_abort("Informe siglas ou grupos em {.arg tribunal}.")
  }
  grupos <- names(grupos_tribunais_datajud())
  unique(unlist(lapply(trimws(tribunal), function(t) {
    if (tolower(t) %in% grupos) {
      if (tolower(t) == "todos" && length(tribunal) > 1L) cli::cli_abort("Use todos sozinho.")
      toupper(datajud_listar_tribunais(tolower(t))$sigla)
    } else {
      selecionar_tribunais_coleta(validar_tribunal_pesquisa(t))
    }
  }), use.names = FALSE))
}

validar_seed <- function(seed) {
  if (!is.numeric(seed) || length(seed) != 1L || !is.finite(seed) ||
      seed < 0 || seed > .Machine$integer.max || seed != floor(seed)) {
    cli::cli_abort("{.arg seed} deve ser um inteiro entre 0 e 2147483647.")
  }
  as.integer(seed)
}
