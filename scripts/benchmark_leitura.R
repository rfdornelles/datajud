# Execute na raiz. Mede leitura em lotes de 100 com IDs e números sintéticos.
# A memória é o pico do heap R (células e vetores), não o RSS do processo.
pkgload::load_all(quiet = TRUE, compile = FALSE, helpers = FALSE)
base <- jsonlite::read_json("tests/testthat/fixtures/resposta_processo_valida.json")
base[["_source"]]$movimentos <- lapply(1:10, function(j) {
  m <- base[["_source"]]$movimentos[[1]]
  m$codigo <- 100L + j
  m
})
pagina <- function(inicio) {
  lapply(inicio + seq_len(100L), function(i) {
    h <- base
    id <- paste0("id-", i)
    h[["_source"]]$id <- id
    h[["_source"]]$numeroProcesso <- sprintf("%020d", i)
    h$sort <- list(1681366085550 + i, id)
    h
  })
}
medir <- function(fun, n, fator) {
  h <- pagina(0)
  invisible(fun(h))
  tempos <- replicate(5, {
    gc(reset = TRUE)
    decorrido <- system.time({
      for (j in seq(0L, n - 1L, by = 100L)) {
        x <- fun(pagina(j))
        stopifnot(nrow(x) == fator * 100L, length(unique(x$id)) == 100L)
      }
    }, gcFirst = FALSE)
    c(segundos = unname(decorrido["elapsed"]), heap_MiB = sum(gc()[, ncol(gc())]))
  })
  c(mediana_s = median(tempos[1, ]), pico_heap_MiB = max(tempos[2, ]))
}
if (sys.nframe() == 0L) {
  for (n in c(100L, 1000L, 10000L, 90000L)) {
    print(rbind(processos = c(n = n, medir(datajud_ler_processo, n, 1)),
                movimentos = c(n = n, medir(datajud_ler_movimentacoes, n, 10))))
  }
}
