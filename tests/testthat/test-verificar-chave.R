test_that("a verificação semanal rejeita falsos positivos e usa apenas size zero", {
  verificar <- getFromNamespace("verificar_chave_pacote", "datajud")
  withr::local_envvar(DATAJUD_API_KEY = "chave-manual-invalida")
  local({
    chamadas <- 0L
    status <- 200L
    wiki <- 0L
    nova <- chave_publica_teste()
    testthat::local_mocked_bindings(
      obter_chave_publica_cnj = function() { wiki <<- wiki + 1L; nova },
      .package = "datajud"
    )
    httr2::local_mocked_responses(function(req) {
      chamadas <<- chamadas + 1L
      expect_equal(jsonlite::parse_json(rawToChar(req$body$data))$size, 0)
      if (status == 0) stop("timeout")
      httr2::response(status_code = status, headers = list("Content-Type" = "application/json"),
                      body = charToRaw(texto_fixture("resposta_vazia.json")))
    })
    expect_null(verificar())
    for (s in c(0L, 429L, 503L)) {
      status <- s
      expect_error(verificar(), class = "datajud_erro_http")
    }
    expect_equal(wiki, 0)
    status <- 403L
    expect_error(verificar(), class = "datajud_erro_autenticacao")
    nova <- "invalida"
    expect_error(verificar(), class = "datajud_erro_credencial")
    nova <- getFromNamespace("DATAJUD_CHAVE_PUBLICA_ATUAL", "datajud")
    expect_error(verificar(), "a chave recusada")
  })
  i <- 0L
  httr2::local_mocked_responses(function(req) {
    i <<- i + 1L
    switch(i, httr2::response(status_code = 401),
      httr2::response(headers = list("Content-Type" = "text/html"),
        body = charToRaw(paste0("<strong>APIKey atual</strong><strong>", chave_publica_teste(), "</strong>"))),
      httr2::response(headers = list("Content-Type" = "application/json"),
        body = charToRaw(texto_fixture("resposta_vazia.json"))))
  })
  expect_identical(verificar(), chave_publica_teste())
  expect_equal(i, 3L)
})
