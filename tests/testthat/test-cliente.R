test_that("cliente usa argumento antes da variável de ambiente", {
  withr::local_envvar(DATAJUD_API_KEY = chave_publica_teste(1), DATAJUD_EMAIL = "ambiente@exemplo.org")

  cliente <- datajud::datajud_cliente(
    api_key = chave_publica_teste(2),
    email = "argumento@exemplo.org",
    timeout = 10
  )

  expect_s3_class(cliente, "datajud_cliente")
  expect_identical(cliente$api_key, chave_publica_teste(2))
  expect_identical(cliente$email, "argumento@exemplo.org")
  expect_identical(cliente$timeout, 10)
})

test_that("cliente sem e-mail não adiciona e-mail ao User-Agent", {
  cliente <- datajud::datajud_cliente(chave_publica_teste(), email = "")
  user_agent <- getFromNamespace("cliente_user_agent", "datajud")
  expect_identical(cliente$email, "")
  expect_false(grepl("e-mail", user_agent(cliente)))
})

test_that("impressão do cliente não expõe a chave", {
  chave <- chave_publica_teste(3)
  cliente <- datajud::datajud_cliente(chave, email = "a@b.org")
  saida <- testthat::capture_messages(print(cliente))
  expect_true(any(grepl("a@b.org", saida, fixed = TRUE)))
  expect_false(any(grepl(chave, saida, fixed = TRUE)))
})

test_that("leitores retornam valores sem criar objetos globais", {
  dados <- carregar_fixture("resposta_processo_valida.json")
  antes <- ls(envir = .GlobalEnv, all.names = TRUE)

  datajud::datajud_ler_processo(list(dados))
  datajud::datajud_ler_movimentacoes(list(dados))

  depois <- ls(envir = .GlobalEnv, all.names = TRUE)
  expect_identical(depois, antes)
})

test_that("coleta usa 180 segundos por padrão e respeita o timeout explícito", {
  withr::local_envvar(DATAJUD_API_KEY = chave_publica_teste())
  tempos <- numeric()
  httr2::local_mocked_responses(function(req) {
    tempos <<- c(tempos, req$options$timeout_ms)
    httr2::response(
      status_code = 200L,
      headers = list("content-type" = "application/json"),
      body = charToRaw('{"hits":{"total":{"value":0,"relation":"eq"},"hits":[]}}')
    )
  })
  for (cliente in list(NULL, datajud::datajud_cliente(timeout = 45))) {
    datajud::datajud_coletar_processos(
      "TJSP", withr::local_tempdir(), assunto_codigo = 899,
      verboso = FALSE, cliente = cliente
    )
  }
  expect_equal(tempos, c(180000, 45000))
})

test_that("a chave local só é renovada depois de recusa, sem gravar chaves manuais", {
  withr::local_envvar(DATAJUD_API_KEY = NA)
  cache <- new.env(parent = emptyenv())
  wiki <- 0L
  nova <- chave_publica_teste(2)
  testthat::local_mocked_bindings(
    chaves_sessao = cache,
    obter_chave_publica_cnj = function() { wiki <<- wiki + 1L; nova },
    .package = "datajud"
  )
  cliente <- datajud::datajud_cliente()
  chamadas <- 0L
  httr2::local_mocked_responses(function(req) {
    chamadas <<- chamadas + 1L
    if (chamadas == 2L) return(httr2::response(status_code = 401L))
    httr2::response(headers = list("Content-Type" = "application/json"),
                    body = charToRaw(texto_fixture("resposta_vazia.json")))
  })
  pesquisar <- function() datajud::datajud_pesquisar_processos("TJMG", assunto_codigo = 899, cliente = cliente)
  pesquisar()
  expect_equal(wiki, 0L)
  pesquisar()
  expect_identical(datajud::datajud_cliente()$api_key, nova)
  pesquisar()
  expect_equal(wiki, 1L)
  expect_equal(chamadas, 4L)
})

test_that("recusa persistente não substitui a chave nem entra em ciclo", {
  withr::local_envvar(DATAJUD_API_KEY = NA)
  cache <- new.env(parent = emptyenv())
  chamadas <- 0L
  wiki <- 0L
  testthat::local_mocked_bindings(
    chaves_sessao = cache,
    obter_chave_publica_cnj = function() { wiki <<- wiki + 1L; chave_publica_teste() },
    .package = "datajud"
  )
  httr2::local_mocked_responses(function(req) {
    chamadas <<- chamadas + 1L
    httr2::response(status_code = 403L)
  })
  pesquisar <- function() datajud::datajud_pesquisar_processos("TJMG", assunto_codigo = 899)
  expect_error(pesquisar(), class = "datajud_erro_autenticacao")
  expect_equal(chamadas, 2)
  expect_null(cache$vigente)
  withr::local_envvar(DATAJUD_API_KEY = chave_publica_teste(2))
  expect_error(pesquisar(), class = "datajud_erro_autenticacao")
  expect_equal(chamadas, 3)
  expect_equal(wiki, 1)
})
