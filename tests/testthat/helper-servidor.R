servidor_coleta <- function(siglas, delay = 0.25, env = parent.frame()) {
  python <- Sys.which("python3")
  if (!nzchar(python)) testthat::skip("Python 3 indisponível")
  pasta <- withr::local_tempdir(.local_envir = env)
  writeLines(as.character(delay), file.path(pasta, "delay"))
  proc <- processx::process$new(python, c(
    testthat::test_path("fixtures", "servidor_coleta.py"), pasta
  ), stderr = "|")
  withr::defer(proc$kill(), envir = env)
  porta <- file.path(pasta, "port")
  for (i in seq_len(200)) {
    if (file.exists(porta) && file.size(porta)) break
    if (!proc$is_alive()) stop(proc$read_all_error())
    Sys.sleep(0.025)
  }
  url <- paste0("http://127.0.0.1:", readLines(porta, warn = FALSE), "/")
  testthat::local_mocked_bindings(
    datajud_listar_tribunais = function() data.frame(sigla = siglas, url = paste0(url, siglas)),
    aux_retorna_endpoint = function(tribunal) paste0(url, tribunal),
    .package = "datajud", .env = env
  )
  pasta
}
