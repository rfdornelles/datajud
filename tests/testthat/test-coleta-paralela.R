test_that("fila dinâmica respeita cursores, simultaneidade e ordem", {
  siglas <- c("TJAC", "TJAL", "TJAM", "TJAP", "TJBA")
  pasta <- servidor_coleta(siglas)
  file.create(file.path(pasta, "slow"))
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  x <- datajud::datajud_coletar_processos(
    diretorio = withr::local_tempdir(), assunto_codigo = 899, pausa = 0,
    size = 1, cliente = cliente
  )
  expect_named(x, siglas)
  log <- utils::read.table(file.path(pasta, "log"))
  expect_equal(max(log$V5), 4)
  expect_true(all(log$V6 == 200))
  expect_lt(min(log$V3[log$V1 == "TJBA"]), max(log$V4[log$V1 == "TJAC"]))
  for (s in siglas) {
    linhas <- log[log$V1 == s, ]
    expect_equal(linhas$V2, 1:2)
    expect_gte(linhas$V3[2], linhas$V4[1])
    expect_equal(x[[s]]$metadados$registros, 2)
  }
  unlink(file.path(pasta, "slow"))
  writeLines("0", file.path(pasta, "delay"))
  y <- datajud::datajud_coletar_processos(
    diretorio = withr::local_tempdir(), assunto_codigo = 899, pausa = 0,
    size = 1, cliente = cliente, max_active = 1, verboso = FALSE
  )
  hashes <- function(z) unname(tools::md5sum(unlist(lapply(z, "[[", "arquivos"))))
  expect_identical(hashes(x), hashes(y))
})

test_that("falhas preservam páginas e retomam apenas os tribunais pendentes", {
  siglas <- c("TJAC", "TJAL", "TJAM")
  pasta <- servidor_coleta(siglas, delay = 0.01)
  destino <- withr::local_tempdir()
  writeLines("503", file.path(pasta, "TJAC"))
  writeLines("429", file.path(pasta, "TJAL"))
  coletar <- function(verboso) datajud::datajud_coletar_processos(
    diretorio = destino, assunto_codigo = 899, pausa = 0,
    size = 1, max_active = 2, verboso = verboso,
    cliente = datajud::datajud_cliente(chave_publica_teste(), max_tentativas = 1)
  )
  log <- utils::capture.output(
    expect_error(coletar(TRUE), class = "datajud_erro_coleta_interrompida"),
    type = "message"
  )
  expect_false(any(grepl(chave_publica_teste(), log, fixed = TRUE)))
  expect_true(any(grepl("503", log)))
  expect_true(any(grepl("429", log)))
  x <- datajud::datajud_abrir_coleta(destino)
  expect_equal(x$TJAC$metadados$registros, 1)
  expect_equal(x$TJAM$metadados$registros, 2)
  unlink(file.path(pasta, c("TJAC", "TJAL")))
  expect_silent(y <- coletar(FALSE))
  expect_equal(y$TJAC$metadados$registros, 2)
  expect_identical(x$TJAM$paginas, y$TJAM$paginas)
  expect_equal(nrow(utils::read.table(file.path(pasta, "log"))), 8)
})

test_that("max_active exige inteiro positivo finito", {
  for (n in list(0, -1, 1.5, Inf, NA, NULL, "4", c(1, 2))) {
    expect_error(datajud::datajud_coletar_processos(
      diretorio = tempfile(), assunto_codigo = 899, max_active = n
    ), "max_active")
  }
})

test_that("timeout e encerramento da sessão isolam o tribunal afetado", {
  pasta <- servidor_coleta(c("TJAC", "TJAL", "TJAM"), delay = 0.2)
  destino <- withr::local_tempdir()
  criar <- datajud:::nova_sessao_coleta
  sessoes <- list()
  evento <- datajud:::evento_coleta
  testthat::local_mocked_bindings(
    nova_sessao_coleta = function(cliente) {
      s <- criar(cliente)
      sessoes[[length(sessoes) + 1L]] <<- s
      s
    },
    evento_coleta = function(p, sigla, evento_recebido) {
      evento(p, sigla, evento_recebido)
      if (sigla == "TJAC" && evento_recebido$tipo == "busca" && evento_recebido$dados == 2) {
        for (s in sessoes) if (s$get_pid() == evento_recebido$pid) s$kill()
      }
    }, .package = "datajud"
  )
  coletar <- function(timeout) datajud::datajud_coletar_processos(
    diretorio = destino, assunto_codigo = 899, pausa = 0, size = 1,
    max_active = 2, cliente = datajud::datajud_cliente(chave_publica_teste(),
                                                       timeout = timeout, max_tentativas = 1)
  )
  expect_error(coletar(10), class = "datajud_erro_coleta_interrompida")
  expect_true(all(vapply(sessoes, function(s) !s$is_alive(), logical(1))))
  x <- datajud::datajud_abrir_coleta(destino)
  expect_equal(x$TJAC$metadados$registros, 1)
  expect_equal(x$TJAM$metadados$registros, 2)
  destino <- withr::local_tempdir()
  writeLines("0.4", file.path(pasta, "delay"))
  expect_error(coletar(0.1), class = "datajud_erro_coleta_interrompida")
  expect_true(all(vapply(sessoes, function(s) !s$is_alive(), logical(1))))
})

test_that("interrupção do coordenador encerra as sessões e permite retomar", {
  pasta <- servidor_coleta(c("TJAC", "TJAL"), delay = 0.05)
  destino <- withr::local_tempdir()
  criar <- datajud:::nova_sessao_coleta
  sessoes <- list()
  processar <- datajud:::evento_coleta
  interromper <- TRUE
  testthat::local_mocked_bindings(
    nova_sessao_coleta = function(cliente) {
      s <- criar(cliente)
      sessoes[[length(sessoes) + 1L]] <<- s
      s
    },
    evento_coleta = function(p, sigla, evento) {
      processar(p, sigla, evento)
      if (evento$tipo == "pagina" && interromper) {
        signalCondition(structure(list(), class = c("interrupt", "condition")))
      }
    }, .package = "datajud"
  )
  coletar <- function() datajud::datajud_coletar_processos(
    diretorio = destino, assunto_codigo = 899, pausa = 0.2,
    size = 1, cliente = datajud::datajud_cliente(chave_publica_teste())
  )
  expect_true(tryCatch(coletar(), interrupt = function(e) TRUE))
  expect_true(all(vapply(sessoes, function(s) !s$is_alive(), logical(1))))
  interromper <- FALSE
  x <- coletar()
  expect_equal(x$TJAC$metadados$registros, 2)
  expect_equal(x$TJAL$metadados$registros, 2)
})

test_that("painel apresenta os tribunais ativos sem expor dados dos processos", {
  p <- new.env(parent = emptyenv())
  p$inicio <- Sys.time()
  p$total <- 5L
  p$novos <- p$anteriores <- p$paginas <- 1
  p$concluidos <- p$falhas <- p$limitados <- 0L
  p$ativos <- list(TJAC = list(inicio = Sys.time(), numero = 2,
                              registros = 1, etapa = "Aguardando API"))
  p$ansi <- TRUE
  withr::local_options(list(cli.width = 120L))
  log <- utils::capture.output(datajud:::painel_coleta(p), type = "message")
  expect_true(any(grepl("TJAC.*Aguardando API", log)))
  expect_true(any(grepl("Total: 2", log)))
  suppressMessages(datajud:::limpar_painel_coleta(p))
  expect_null(p$altura)
})
