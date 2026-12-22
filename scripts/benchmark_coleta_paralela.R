# Executar na raiz com o pacote instalado. Usa apenas a interface local.
pkgload::load_all(quiet = TRUE)
source("tests/testthat/helper-fixtures.R")
source("tests/testthat/helper-servidor.R")

medir <- function(n) {
  siglas <- toupper(datajud_listar_tribunais()$sigla[1:16])
  pasta <- servidor_coleta(siglas, delay = 0.4)
  destino <- withr::local_tempdir()
  monitor <- callr::r_bg(function(pid, fim) {
    pai <- ps::ps_handle(pid)
    pico <- 0
    while (!file.exists(fim)) {
      processos <- c(list(pai), ps::ps_children(pai))
      rss <- vapply(processos, function(p) {
        tryCatch(if (ps::ps_pid(p) == Sys.getpid()) 0 else
          ps::ps_memory_info(p)[["rss"]], error = function(e) 0)
      }, numeric(1))
      pico <- max(pico, sum(rss))
      Sys.sleep(0.05)
    }
    pico / 1024^2
  }, list(Sys.getpid(), file.path(pasta, "fim")))
  on.exit(monitor$kill(), add = TRUE)
  tempo <- system.time(x <- datajud_coletar_processos(
    diretorio = destino, assunto_codigo = 899, size = 1, pausa = 0,
    max_active = n, cliente = datajud_cliente(chave_publica_teste()), verboso = FALSE
  ))[["elapsed"]]
  file.create(file.path(pasta, "fim"))
  monitor$wait()
  log <- read.table(file.path(pasta, "log"))
  hashes <- unname(tools::md5sum(unlist(lapply(x, "[[", "arquivos"))))
  stopifnot(length(hashes) == 32, max(log$V5) <= n)
  print(data.frame(sessoes = n, simultaneas = max(log$V5), segundos = tempo,
                   processos_s = length(hashes)/tempo, consultas_s = nrow(log)/tempo,
                   erros = sum(log$V6 != 200), rss_MiB = monitor$get_result()))
  hashes
}
referencia <- medir(1L)
for (n in c(2, 4, 8, 16)) stopifnot(identical(medir(n), referencia))
