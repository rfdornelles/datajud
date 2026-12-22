# A única saída de dados é a chave pública validada para o job de publicação.
pkgload::load_all(quiet = TRUE, helpers = FALSE)
nova <- verificar_chave_pacote()
if (is.null(nova)) {
  message("A chave distribuída continua válida.")
} else {
  message("A API aceitou uma nova chave pública.")
  if (nzchar(Sys.getenv("GITHUB_OUTPUT"))) {
    cat("chave=", nova, "\n", file = Sys.getenv("GITHUB_OUTPUT"), sep = "", append = TRUE)
  }
}
