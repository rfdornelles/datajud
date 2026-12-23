#!/usr/bin/env Rscript

if (!requireNamespace("datajud", quietly = TRUE)) {
  cli::cli_abort(
    "Instale o pacote datajud antes de executar este probe opcional."
  )
}
argumentos <- commandArgs(trailingOnly = TRUE)
tribunal <- if (length(argumentos) >= 1L) argumentos[[1]] else "TJSP"
cliente <- getFromNamespace("datajud_cliente", "datajud")()
endpoint <- getFromNamespace("aux_retorna_endpoint", "datajud")(tribunal)
executar_probe <- getFromNamespace("executar_probe_contrato", "datajud")
imprimir_probe <- getFromNamespace("imprimir_probe_contrato", "datajud")
resultado <- executar_probe(endpoint, cliente)
imprimir_probe(resultado)
