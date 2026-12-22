resposta_coleta_ndjson <- function(ids, cursores, total = length(ids),
                                    relacao = "eq") {
  hits <- Map(function(id, cursor) {
    list(
      `_source` = list(id = id, numeroProcesso = paste0("processo-", id)),
      sort = cursor
    )
  }, ids, cursores)
  list(hits = list(
    total = list(value = as.integer(total), relation = relacao),
    hits = unname(hits)
  ))
}

ler_manifesto_teste <- function(diretorio) {
  jsonlite::read_json(
    file.path(diretorio, "manifesto.json"),
    simplifyVector = FALSE
  )
}

test_that("NDJSON nativo preserva tipos, caracteres e retomada de página truncada", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  resposta <- carregar_fixture("resposta_pesquisa_processos.json")
  resposta$hits$hits[[1]]$extra <- list(
    texto = "Órgão\ncom \"aspas\" e \\",
    vazio = list(), nulo = NULL, vetor = list(1L), decimal = 0.75,
    inteiro = 1L, logico = TRUE
  )
  chamadas <- 0L
  httr2::local_mocked_responses(function(req) {
    chamadas <<- chamadas + 1L
    if (chamadas == 2L) {
      consulta <- jsonlite::parse_json(rawToChar(req$body$data))
      expect_identical(consulta$search_after, resposta$hits$hits[[1]]$sort)
      resposta$hits$hits <- resposta$hits$hits[2]
    }
    json <- datajud:::serializar_objeto_coleta(resposta, pretty = TRUE)
    json <- sub('"inteiro": 1,', '"inteiro": 1.0,', json, fixed = TRUE)
    if (chamadas == 1L) expect_match(json, '"inteiro": 1.0,', fixed = TRUE)
    httr2::response(headers = list(`Content-Type` = "application/json"),
                    body = charToRaw(enc2utf8(json)))
  })
  nativo <- datajud:::pagina_ndjson_cpp
  quantidades <- integer()
  testthat::local_mocked_bindings(
    pagina_ndjson_cpp = function(corpo, quantidade) {
      quantidades <<- c(quantidades, quantidade)
      nativo(corpo, quantidade)
    }, .package = "datajud"
  )
  coletar <- function(limite) datajud::datajud_coletar_processos(
    "TJSP", diretorio, assunto_codigo = 899, size = 2,
    limite_registros = limite, pausa = 0, cliente = cliente
  )
  parcial <- coletar(1)
  primeira <- ler_manifesto_teste(diretorio)$paginas[[1]]
  expect_length(readLines(parcial$arquivos), 1L)
  completa <- coletar(Inf)
  expect_identical(quantidades, c(1L, 1L))
  expect_identical(completa$metadados$estado, "completa")
  aberta <- datajud::datajud_abrir_coleta(diretorio)
  for (i in 1:2) {
    pagina <- datajud::datajud_ler_pagina(aberta, i)
    expect_identical(pagina$hits, resposta$hits$hits[i])
  }
  manifesto <- ler_manifesto_teste(diretorio)
  expect_false(any(c("indice_cursores", "paginas_json", "corpo_http") %in% names(manifesto)))
  expect_identical(manifesto$paginas[[1]], primeira)
})

test_that("índice de cursores reconhece timestamps relidos do manifesto", {
  pagina <- list(proximo_cursor = list(1000L, "id-a"))
  manifesto <- datajud:::preparar_cache_coleta(list(paginas = list(pagina)))
  expect_true(datajud:::cursor_ja_gravado(list(1000, "id-a"), manifesto))
  expect_false(datajud:::cursor_ja_gravado(list(1000, "id-b"), manifesto))
  expect_false(datajud:::cursor_ja_gravado(list(1001, "id-a"), manifesto))
})

test_that("conversão nativa rejeita estruturas inválidas antes de publicar a página", {
  destino <- tempfile()
  for (texto in c("{", "{}", '{"hits":{"hits":[]}}')) {
    expect_error(
      datajud:::escrever_pagina_ndjson(list(list()), destino, charToRaw(texto)),
      "incompat"
    )
    expect_false(file.exists(destino))
  }
})

test_that("coleta completa grava NDJSON atômico e retorna apenas caminhos", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  chamadas <- 0L
  consultas <- list()
  resposta <- resposta_coleta_ndjson(
    c("id-1", "id-2"),
    list(list(1000, "id-1"), list(1001, "id-2")),
    total = 2L
  )
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      chamadas <<- chamadas + 1L
      consultas[[chamadas]] <<- query
      resposta
    },
    .package = "datajud"
  )

  coleta <- datajud::datajud_coletar_processos(
    "TJSP",
    diretorio,
    assunto_codigo = 899,
    size = 2,
    pausa = 0,
    cliente = cliente
  )

  expect_s3_class(coleta, "datajud_coleta")
  expect_false("hits" %in% names(coleta))
  expect_identical(coleta$metadados$estado, "completa")
  expect_identical(coleta$metadados$registros, 2L)
  expect_identical(coleta$metadados$paginas, 1L)
  expect_length(coleta$arquivos, 1L)
  expect_true(file.exists(coleta$manifesto))
  expect_true(file.exists(coleta$arquivos))
  expect_length(readLines(coleta$arquivos, warn = FALSE), 2L)
  expect_false(any(grepl(
    "^\\.pagina-",
    list.files(diretorio, all.files = TRUE)
  )))
  expect_false(file.exists(paste0(coleta$manifesto, ".anterior")))
  expect_identical(
    vapply(consultas[[1]]$sort, names, character(1)),
    c("@timestamp", "id.keyword")
  )

  manifesto <- ler_manifesto_teste(diretorio)
  expect_identical(manifesto$motivo_termino, "total_informado")
  expect_true("proximo_cursor" %in% names(manifesto))
  expect_null(manifesto$proximo_cursor)
  expect_identical(
    unname(tools::md5sum(coleta$arquivos)),
    manifesto$paginas[[1]]$checksum_md5
  )
  conteudo <- paste(readLines(coleta$manifesto, warn = FALSE), collapse = "")
  expect_false(grepl(cliente$api_key, conteudo, fixed = TRUE))
  expect_false(grepl("authorization", conteudo, ignore.case = TRUE))

  repetida <- datajud::datajud_coletar_processos(
    "TJSP",
    diretorio,
    assunto_codigo = 899,
    size = 2,
    pausa = 0,
    cliente = cliente
  )
  expect_identical(chamadas, 1L)
  expect_identical(repetida$arquivos, coleta$arquivos)
  expect_error(
    datajud::datajud_coletar_processos(
      diretorio = diretorio, assunto_codigo = 899, size = 2,
      pausa = 0, cliente = cliente
    ),
    "coleta individual", class = "datajud_erro_coleta_incompativel"
  )
  expect_identical(chamadas, 1L)
})

test_that("página vazia conclui sem criar arquivo de dados", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      resposta_coleta_ndjson(character(), list(), total = 0L)
    },
    .package = "datajud"
  )

  coleta <- datajud::datajud_coletar_processos(
    "TJSP",
    diretorio,
    assunto_codigo = 899,
    pausa = 0,
    cliente = cliente
  )
  manifesto <- ler_manifesto_teste(diretorio)

  expect_length(coleta$arquivos, 0L)
  expect_identical(coleta$metadados$estado, "completa")
  expect_identical(coleta$metadados$requisicoes, 1L)
  expect_identical(manifesto$motivo_termino, "pagina_vazia")
  expect_identical(manifesto$pagina_terminal_vazia, 1L)
  expect_true("proximo_cursor" %in% names(manifesto))
})

test_that("coleta padrão ultrapassa 10 mil registros e 100 páginas", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  chamadas <- 0L
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      chamadas <<- chamadas + 1L
      inicio <- (chamadas - 1L) * query$size + 1L
      if (inicio > 10001L) {
        return(resposta_coleta_ndjson(character(), list(), 10000L, "gte"))
      }
      indices <- seq.int(inicio, min(inicio + query$size - 1L, 10001L))
      ids <- paste0("id-", indices)
      resposta_coleta_ndjson(ids, Map(list, indices, ids), 10000L, "gte")
    },
    .package = "datajud"
  )

  coleta <- datajud::datajud_coletar_processos(
    "TJSP", diretorio, assunto_codigo = 899, pausa = 0, cliente = cliente
  )
  manifesto <- ler_manifesto_teste(diretorio)

  expect_identical(coleta$metadados$estado, "completa")
  expect_identical(coleta$metadados$registros, 10001L)
  expect_identical(coleta$metadados$paginas, 101L)
  expect_identical(chamadas, 102L)
  expect_identical(manifesto$motivo_termino, "pagina_vazia")
  expect_identical(manifesto$pagina_terminal_vazia, 102L)
  expect_named(manifesto$limites, c("registros", "paginas", "pausa_segundos"))
  expect_null(manifesto$limites$registros)
  expect_null(manifesto$limites$paginas)
  expect_identical(datajud::datajud_abrir_coleta(diretorio)$metadados$registros, 10001L)
})

test_that("omitir tribunal coleta todos os endpoints com um cliente", {
  diretorio <- withr::local_tempdir()
  catalogo <- datajud::datajud_listar_tribunais()
  siglas <- toupper(catalogo$sigla)
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  chamadas_cliente <- 0L
  endpoints <- character()
  testthat::local_mocked_bindings(
    datajud_cliente = function(...) {
      chamadas_cliente <<- chamadas_cliente + 1L
      cliente
    },
    requisitar_api_datajud = function(cliente, endpoint, query) {
      endpoints <<- c(endpoints, endpoint)
      resposta_coleta_ndjson(character(), list(), 0L)
    },
    .package = "datajud"
  )

  coletas <- datajud::datajud_coletar_processos(
    diretorio = diretorio, assunto_codigo = c(899, 900, 4829), pausa = 0, max_active = 1L
  )

  expect_named(coletas, siglas)
  expect_identical(endpoints, catalogo$url)
  expect_identical(chamadas_cliente, 1L)
  expect_true(all(vapply(coletas, inherits, logical(1), "datajud_coleta")))
  expect_identical(unname(vapply(coletas, function(x) basename(x$diretorio),
    character(1))), siglas)
  expect_identical(coletas$TJSP$metadados$estado, "completa")
  expect_named(datajud::datajud_abrir_coleta(diretorio), siglas)

  repetidas <- datajud::datajud_coletar_processos(
    "todos", diretorio, assunto_codigo = c(899, 900, 4829), pausa = 0
  )
  expect_named(repetidas, siglas)
  expect_identical(endpoints, catalogo$url)
  expect_identical(chamadas_cliente, 1L)
})

test_that("tribunais têm cursores independentes e retomam após falha", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  endpoint_trf <- datajud::aux_retorna_endpoint("TRF1")
  endpoint_tjsp <- datajud::aux_retorna_endpoint("TJSP")
  endpoints <- character()
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      endpoints <<- c(endpoints, endpoint)
      if (identical(endpoint, endpoint_trf)) {
        if (!is.null(query$search_after)) {
          stop("falha simulada")
        }
        return(resposta_coleta_ndjson("id-1", list(list(1000, "id-1")), 2L, "gte"))
      }
      expect_null(query$search_after)
      resposta_coleta_ndjson("id-1", list(list(1000, "id-1")), 1L)
    },
    .package = "datajud"
  )

  expect_error(
    datajud::datajud_coletar_processos(
      c("TRF01", "TRF1", "TJSP"), diretorio, assunto_codigo = 899, max_active = 1L,
      size = 1, pausa = 0, cliente = cliente
    ),
    "TRF1", class = "datajud_erro_coleta_interrompida"
  )
  expect_identical(endpoints, c(endpoint_trf, endpoint_trf, endpoint_tjsp))
  parciais <- datajud::datajud_abrir_coleta(diretorio)
  expect_identical(parciais$TRF1$metadados$estado, "parcial")
  expect_identical(parciais$TJSP$metadados$estado, "completa")
  checksum <- parciais$TRF1$paginas[[1]]$checksum_md5

  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      endpoints <<- c(endpoints, endpoint)
      expect_identical(unclass(query$search_after), list(1000L, "id-1"))
      resposta_coleta_ndjson("id-2", list(list(1001, "id-2")), 2L)
    },
    .package = "datajud"
  )
  retomadas <- datajud::datajud_coletar_processos(
    c("TRF1", "TJSP"), diretorio, assunto_codigo = 899, max_active = 1L,
    size = 1, pausa = 0, cliente = cliente
  )

  expect_named(retomadas, c("TRF1", "TJSP"))
  expect_identical(endpoints, c(endpoint_trf, endpoint_trf, endpoint_tjsp, endpoint_trf))
  expect_identical(retomadas$TRF1$metadados$registros, 2L)
  expect_identical(retomadas$TRF1$metadados$estado, "completa")
  expect_identical(retomadas$TRF1$paginas[[1]]$checksum_md5, checksum)
  expect_identical(retomadas$TJSP$metadados$registros, 1L)
})

test_that("contagem acumulada pode ultrapassar o máximo do tipo integer", {
  manifesto <- datajud:::preparar_cache_coleta(list(
    paginas = list(), contagens = list(registros = 2147480000L)
  ))
  resumo <- datajud:::registrar_pagina_coleta(manifesto, list(
    numero = 1L, registros = 10000L, proximo_cursor = list(1000, "id-1")
  ))
  expect_equal(resumo$contagens$registros, 2147490000)
  numero <- .Machine$integer.max + 1
  expect_identical(datajud:::nome_arquivo_pagina(numero), "pagina-2147483648.ndjson")
  expect_identical(datajud:::validar_numero_pagina_coleta(numero, numero), numero)
})

test_that("limite de registros não grava hits além do solicitado", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  respostas <- list(
    resposta_coleta_ndjson(
      c("id-1", "id-2", "id-3"),
      list(
        list(1000, "id-1"),
        list(1001, "id-2"),
        list(1002, "id-3")
      ),
      total = 10L,
      relacao = "gte"
    ),
    resposta_coleta_ndjson(
      c("id-3", "id-4"),
      list(list(1002, "id-3"), list(1003, "id-4")),
      total = 4L
    )
  )
  consultas <- list()
  chamada <- 0L
  pausas <- numeric()
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      chamada <<- chamada + 1L
      consultas[[chamada]] <<- query
      respostas[[chamada]]
    },
    aguardar_proxima_pagina = function(pausa) {
      pausas <<- c(pausas, pausa)
      invisible(NULL)
    },
    .package = "datajud"
  )

  limitada <- datajud::datajud_coletar_processos(
    "TJSP",
    diretorio,
    assunto_codigo = 899,
    size = 3,
    limite_registros = 2,
    limite_paginas = 100,
    pausa = 0.25,
    cliente = cliente
  )
  expect_identical(limitada$metadados$estado, "limite_registros")
  expect_length(readLines(limitada$arquivos[[1]], warn = FALSE), 2L)
  manifesto_limitado <- ler_manifesto_teste(diretorio)
  expect_identical(manifesto_limitado$limites$registros, 2L)
  expect_identical(manifesto_limitado$limites$paginas, 100L)
  expect_identical(
    manifesto_limitado$proximo_cursor,
    list(1001L, "id-2")
  )

  concluida <- datajud::datajud_coletar_processos(
    "TJSP",
    diretorio,
    assunto_codigo = 899,
    size = 3,
    pausa = 0.25,
    cliente = cliente
  )
  expect_identical(chamada, 2L)
  expect_identical(pausas, 0.25)
  expect_identical(
    unclass(consultas[[2]]$search_after),
    list(1001L, "id-2")
  )
  expect_identical(concluida$metadados$estado, "completa")
  expect_identical(concluida$metadados$registros, 4L)
  expect_null(ler_manifesto_teste(diretorio)$limites$registros)
  expect_null(ler_manifesto_teste(diretorio)$limites$paginas)
  expect_identical(basename(concluida$arquivos), c(
    "pagina-000001.ndjson",
    "pagina-000002.ndjson"
  ))
})

test_that("falha intermediária é registrada e retomada sem duplicar página", {
  diretorio <- withr::local_tempdir()
  chave <- chave_publica_teste()
  cliente <- datajud::datajud_cliente(chave)
  pagina_1 <- resposta_coleta_ndjson(
    "id-1",
    list(list(1000, "id-1")),
    total = 3L,
    relacao = "gte"
  )
  chamada <- 0L
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      chamada <<- chamada + 1L
      if (chamada == 1L) {
        return(pagina_1)
      }
      cli::cli_abort(paste("falha simulada", chave))
    },
    aguardar_proxima_pagina = function(pausa) invisible(NULL),
    .package = "datajud"
  )

  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP",
      diretorio,
      assunto_codigo = 899,
      size = 1,
      pausa = 0,
      cliente = cliente
    ),
    "interrompida na página 2",
    class = "datajud_erro_coleta_interrompida"
  )
  parcial <- ler_manifesto_teste(diretorio)
  primeiro_checksum <- parcial$paginas[[1]]$checksum_md5
  expect_identical(parcial$estado, "parcial")
  expect_identical(parcial$falha$pagina, 2L)
  expect_false(grepl(chave, parcial$falha$mensagem, fixed = TRUE))
  expect_identical(parcial$contagens$paginas, 1L)

  consultas_retomada <- list()
  respostas_retomada <- list(
    resposta_coleta_ndjson(
      c("id-2", "id-3"),
      list(list(1001, "id-2"), list(1002, "id-3")),
      total = 3L
    )
  )
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      consultas_retomada[[length(consultas_retomada) + 1L]] <<- query
      respostas_retomada[[length(consultas_retomada)]]
    },
    aguardar_proxima_pagina = function(pausa) invisible(NULL),
    .package = "datajud"
  )
  retomada <- datajud::datajud_coletar_processos(
    "TJSP",
    diretorio,
    assunto_codigo = 899,
    size = 1,
    pausa = 0,
    cliente = cliente
  )

  expect_identical(retomada$metadados$estado, "completa")
  expect_identical(retomada$metadados$registros, 3L)
  expect_length(retomada$arquivos, 2L)
  expect_identical(
    unclass(consultas_retomada[[1]]$search_after),
    list(1000L, "id-1")
  )
  final <- ler_manifesto_teste(diretorio)
  expect_identical(final$paginas[[1]]$checksum_md5, primeiro_checksum)
  expect_identical(final$contagens$paginas, 2L)
})

test_that("consulta incompatível e checksum alterado falham antes da rede", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  chamadas <- 0L
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      chamadas <<- chamadas + 1L
      resposta_coleta_ndjson(
        "id-1",
        list(list(1000, "id-1")),
        total = 10L,
        relacao = "gte"
      )
    },
    .package = "datajud"
  )
  coleta <- datajud::datajud_coletar_processos(
    "TJSP",
    diretorio,
    assunto_codigo = 899,
    size = 1,
    limite_paginas = 1,
    pausa = 0,
    cliente = cliente
  )
  expect_identical(coleta$metadados$estado, "limite_paginas")

  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP",
      diretorio,
      assunto_codigo = 900,
      size = 1,
      pausa = 0,
      cliente = cliente
    ),
    "incompatível",
    class = "datajud_erro_coleta_incompativel"
  )
  expect_identical(chamadas, 1L)

  writeLines("conteúdo alterado", coleta$arquivos[[1]], useBytes = TRUE)
  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP",
      diretorio,
      assunto_codigo = 899,
      size = 1,
      pausa = 0,
      cliente = cliente
    ),
    "checksum inválido",
    class = "datajud_erro_coleta_integridade"
  )
  expect_identical(chamadas, 1L)
})

test_that("cursor não adjacente repetido interrompe um ciclo", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  respostas <- list(
    resposta_coleta_ndjson(
      "id-1", list(list(1000, "id-a")), 10L, "gte"
    ),
    resposta_coleta_ndjson(
      "id-2", list(list(1001, "id-b")), 10L, "gte"
    ),
    resposta_coleta_ndjson(
      "id-3", list(list(1000, "id-a")), 10L, "gte"
    )
  )
  chamada <- 0L
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      chamada <<- chamada + 1L
      respostas[[chamada]]
    },
    aguardar_proxima_pagina = function(pausa) invisible(NULL),
    .package = "datajud"
  )

  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP",
      diretorio,
      assunto_codigo = 899,
      size = 1,
      pausa = 0,
      cliente = cliente
    ),
    "cursor já gravado",
    class = "datajud_erro_coleta_interrompida"
  )
  manifesto <- ler_manifesto_teste(diretorio)
  expect_identical(manifesto$estado, "parcial")
  expect_identical(manifesto$falha$pagina, 3L)
  expect_identical(manifesto$contagens$paginas, 2L)
  expect_length(list.files(diretorio, pattern = "\\.ndjson$"), 2L)
})

test_that("processo repetido na fronteira não é gravado novamente", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  respostas <- list(
    resposta_coleta_ndjson(
      c("id-1", "id-2"),
      list(list(1000, "id-1"), list(1001, "id-2")),
      10L,
      "gte"
    ),
    resposta_coleta_ndjson(
      c("id-2", "id-3"),
      list(list(1002, "id-2"), list(1003, "id-3")),
      10L,
      "gte"
    )
  )
  chamada <- 0L
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      chamada <<- chamada + 1L
      respostas[[chamada]]
    },
    aguardar_proxima_pagina = function(pausa) invisible(NULL),
    .package = "datajud"
  )

  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP",
      diretorio,
      assunto_codigo = 899,
      size = 2,
      pausa = 0,
      cliente = cliente
    ),
    "repetiu processo.*página anterior",
    class = "datajud_erro_coleta_interrompida"
  )
  manifesto <- ler_manifesto_teste(diretorio)
  expect_identical(manifesto$estado, "parcial")
  expect_identical(manifesto$contagens$paginas, 1L)
  expect_length(list.files(diretorio, pattern = "\\.ndjson$"), 1L)
})

test_that("página órfã atômica é reconciliada antes da retomada", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      resposta_coleta_ndjson(
        "id-1", list(list(1000, "id-1")), 10L, "gte"
      )
    },
    .package = "datajud"
  )
  datajud::datajud_coletar_processos(
    "TJSP",
    diretorio,
    assunto_codigo = 899,
    size = 1,
    limite_paginas = 1,
    pausa = 0,
    cliente = cliente
  )

  escrever <- getFromNamespace("escrever_pagina_ndjson", "datajud")
  hit_orfao <- resposta_coleta_ndjson(
    "id-2", list(list(1001, "id-2")), 10L, "gte"
  )$hits$hits
  escrever(hit_orfao, file.path(diretorio, "pagina-000002.ndjson"))

  consultas <- list()
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      consultas[[length(consultas) + 1L]] <<- query
      resposta_coleta_ndjson(character(), list(), 10L, "gte")
    },
    aguardar_proxima_pagina = function(pausa) invisible(NULL),
    .package = "datajud"
  )
  coleta <- datajud::datajud_coletar_processos(
    "TJSP",
    diretorio,
    assunto_codigo = 899,
    size = 1,
    pausa = 0,
    cliente = cliente
  )
  manifesto <- ler_manifesto_teste(diretorio)

  expect_identical(coleta$metadados$estado, "completa")
  expect_identical(coleta$metadados$registros, 2L)
  expect_identical(coleta$metadados$requisicoes, 3L)
  expect_null(manifesto$limites$paginas)
  expect_true(manifesto$paginas[[2]]$recuperada)
  expect_identical(
    unclass(consultas[[1]]$search_after),
    list(1001L, "id-2")
  )
})

test_that("coleta valida diretório, limites, retomada e manifesto", {
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP", character(), assunto_codigo = 899, cliente = cliente
    ),
    "diretorio"
  )
  arquivo <- tempfile()
  writeLines("não é diretório", arquivo)
  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP", arquivo, assunto_codigo = 899, cliente = cliente
    ),
    "não é uma pasta"
  )
  preenchido <- withr::local_tempdir()
  writeLines("arquivo alheio", file.path(preenchido, "dados.txt"))
  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP", preenchido, assunto_codigo = 899, cliente = cliente
    ),
    "não está vazio"
  )
  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP", tempfile(), assunto_codigo = 899,
      limite_registros = 0, cliente = cliente
    ),
    "limite_registros"
  )
  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP", tempfile(), assunto_codigo = 899,
      limite_paginas = -Inf, cliente = cliente
    ),
    "limite_paginas"
  )
  expect_error(
    datajud::datajud_coletar_processos(
      c("todos", "TJSP"), tempfile(), assunto_codigo = 899, cliente = cliente
    ),
    "deve ser informado sozinho"
  )
  expect_error(
    datajud::datajud_coletar_processos(
      c("TJSP", "INEXISTENTE"), tempfile(), assunto_codigo = 899, cliente = cliente
    ),
    "Tribunal não encontrado"
  )
  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP", tempfile(), assunto_codigo = 899,
      pausa = 61, cliente = cliente
    ),
    "pausa"
  )
  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP", tempfile(), assunto_codigo = 899,
      retomar = NA, cliente = cliente
    ),
    "retomar"
  )

  diretorio <- withr::local_tempdir()
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      resposta_coleta_ndjson(character(), list(), 0L)
    },
    .package = "datajud"
  )
  datajud::datajud_coletar_processos(
    "TJSP", diretorio, assunto_codigo = 899, pausa = 0, cliente = cliente
  )
  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP", diretorio, assunto_codigo = 899,
      pausa = 0, retomar = FALSE, cliente = cliente
    ),
    "já possui uma coleta"
  )

  manifesto <- ler_manifesto_teste(diretorio)
  manifesto$versao_esquema <- 999L
  jsonlite::write_json(
    manifesto,
    file.path(diretorio, "manifesto.json"),
    auto_unbox = TRUE,
    null = "null"
  )
  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP", diretorio, assunto_codigo = 899,
      pausa = 0, cliente = cliente
    ),
    "esquema.*incompatível",
    class = "datajud_erro_coleta_incompativel"
  )
})

test_that("validador rejeita adulterações estruturais do manifesto", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      resposta_coleta_ndjson(
        "id-1", list(list(1000, "id-1")), 10L, "gte"
      )
    },
    .package = "datajud"
  )
  datajud::datajud_coletar_processos(
    "TJSP",
    diretorio,
    assunto_codigo = 899,
    size = 1,
    limite_paginas = 1,
    pausa = 0,
    cliente = cliente
  )
  original <- ler_manifesto_teste(diretorio)
  validar <- getFromNamespace("validar_manifesto_coleta", "datajud")
  validar_copia <- function(alterar, padrao) {
    manifesto <- unserialize(serialize(original, NULL))
    manifesto <- alterar(manifesto)
    expect_error(
      validar(
        manifesto,
        diretorio,
        "TJSP",
        original$consulta_hash
      ),
      padrao,
      class = "datajud_erro_coleta_integridade"
    )
  }

  validar_copia(function(x) {
    x$paginas <- "inválido"
    x
  }, "estrutura inválida")
  validar_copia(function(x) {
    x$estado <- "desconhecido"
    x
  }, "estado de coleta inválido")
  validar_copia(function(x) {
    x$consulta$query <- list()
    x
  }, "consulta armazenada")
  validar_copia(function(x) {
    x$contagens$registros <- 2L
    x
  }, "contagens do manifesto")
  validar_copia(function(x) {
    x$contagens$requisicoes <- 0L
    x
  }, "contagens do manifesto")
  validar_copia(function(x) {
    x$paginas[[1]]$numero <- 2L
    x
  }, "numeração.*não é sequencial")
  validar_copia(function(x) {
    x$paginas[[1]]$cursor_utilizado <- list(999, "outro")
    x
  }, "cadeia de cursores")
  validar_copia(function(x) {
    x$paginas[[1]]$recuperada <- NA
    x
  }, "metadados de página inválidos")
  validar_copia(function(x) {
    x$proximo_cursor <- list("timestamp", "id")
    x
  }, "cursor inválido")
  validar_copia(function(x) {
    x$paginas[[1]]$arquivo <- "../pagina-000001.ndjson"
    x
  }, "caminho de página inválido")

  completa <- unserialize(serialize(original, NULL))
  completa$estado <- "completa"
  expect_error(
    validar(completa, diretorio, "TJSP", original$consulta_hash),
    "coleta completa.*próximo cursor",
    class = "datajud_erro_coleta_integridade"
  )
})

test_that("leitura e escrita defensivas rejeitam arquivos inválidos", {
  ler_manifesto <- getFromNamespace("ler_manifesto_coleta", "datajud")
  ler_pagina <- getFromNamespace("ler_pagina_ndjson", "datajud")
  escrever <- getFromNamespace("escrever_pagina_ndjson", "datajud")

  manifesto_invalido <- tempfile(fileext = ".json")
  writeLines("{", manifesto_invalido)
  expect_error(
    ler_manifesto(manifesto_invalido),
    "JSON válido",
    class = "datajud_erro_coleta_integridade"
  )

  pagina_vazia <- tempfile(fileext = ".ndjson")
  file.create(pagina_vazia)
  expect_error(
    ler_pagina(pagina_vazia),
    "vazia ou malformada",
    class = "datajud_erro_coleta_integridade"
  )
  pagina_invalida <- tempfile(fileext = ".ndjson")
  writeLines("{", pagina_invalida)
  expect_error(
    ler_pagina(pagina_invalida),
    "JSON inválido",
    class = "datajud_erro_coleta_integridade"
  )

  diretorio <- withr::local_tempdir()
  existente <- file.path(diretorio, "pagina-000001.ndjson")
  writeLines("ocupado", existente)
  expect_error(
    escrever(list(list()), existente),
    "já existe",
    class = "datajud_erro_coleta_integridade"
  )
})

test_that("coleta completa rejeita página órfã posterior", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      resposta_coleta_ndjson(character(), list(), 0L)
    },
    .package = "datajud"
  )
  datajud::datajud_coletar_processos(
    "TJSP", diretorio, assunto_codigo = 899, pausa = 0, cliente = cliente
  )
  writeLines("{}", file.path(diretorio, "pagina-000001.ndjson"))

  expect_error(
    datajud::datajud_coletar_processos(
      "TJSP", diretorio, assunto_codigo = 899, pausa = 0, cliente = cliente
    ),
    "coleta completa.*páginas órfãs",
    class = "datajud_erro_coleta_integridade"
  )
})

test_that("backup do manifesto é restaurado antes da retomada", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  chamadas <- 0L
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      chamadas <<- chamadas + 1L
      resposta_coleta_ndjson(character(), list(), 0L)
    },
    .package = "datajud"
  )
  coleta <- datajud::datajud_coletar_processos(
    "TJSP", diretorio, assunto_codigo = 899, pausa = 0, cliente = cliente
  )
  backup <- paste0(coleta$manifesto, ".anterior")
  expect_true(file.rename(coleta$manifesto, backup))
  expect_false(file.exists(coleta$manifesto))

  retomada <- datajud::datajud_coletar_processos(
    "TJSP", diretorio, assunto_codigo = 899, pausa = 0, cliente = cliente
  )

  expect_true(file.exists(retomada$manifesto))
  expect_false(file.exists(backup))
  expect_identical(retomada$metadados$estado, "completa")
  expect_identical(chamadas, 1L)
})

test_that("progresso distingue falhas, retomada e processos já gravados", {
  diretorio <- withr::local_tempdir()
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  withr::local_options(list(cli.num_colors = 1L, cli.width = 120L))
  primeira <- TRUE
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      if (endpoint == datajud::aux_retorna_endpoint("TRF1")) {
        if (is.null(query$search_after)) {
          return(resposta_coleta_ndjson("a", list(list(1000, "a")), 2L, "gte"))
        }
        if (primeira) stop("falha simulada ", cliente$api_key)
        return(resposta_coleta_ndjson("b", list(list(1001, "b")), 2L))
      }
      resposta_coleta_ndjson("c", list(list(1002, "c")))
    },
    .package = "datajud"
  )
  coletar <- function(verboso = TRUE) {
    datajud::datajud_coletar_processos(
      c("TRF1", "TJSP"), diretorio, assunto_codigo = 899, max_active = 1L,
      size = 1, pausa = 0, cliente = cliente, verboso = verboso
    )
  }
  mensagens <- function(expr) {
    paste(utils::capture.output(invisible(force(expr)), type = "message"), collapse = " ")
  }
  log <- mensagens(tryCatch(coletar(), datajud_erro_coleta_interrompida = identity))
  expect_match(log, "Buscando página 1.*pelo menos 2.*TRF1 falhou na página 2")
  expect_match(log, "falha simulada.*TJSP concluído.*Falhas: 1")
  expect_match(log, "Processos novos: 2.*Total: 2")
  expect_false(grepl(cliente$api_key, log, fixed = TRUE))

  primeira <- FALSE
  log <- mensagens(coletar())
  expect_match(log, "Retomada.*Buscando página 2.*2 de 2.*100%")
  expect_match(log, "já completa em disco.*Concluídos: 2")
  expect_match(log, "Processos novos: 1.*Já existentes: 2.*Total: 3")
  expect_silent(coletar(FALSE))
  expect_error(coletar(NA), "verboso")
})

test_that("a antiga posição do cliente segue válida na coleta", {
  cliente <- datajud::datajud_cliente(chave_publica_teste())
  testthat::local_mocked_bindings(
    requisitar_api_datajud = function(cliente, endpoint, query) {
      expect_identical(cliente$api_key, chave_publica_teste())
      resposta_coleta_ndjson("a", list(list(1000, "a")))
    },
    .package = "datajud"
  )
  resultado <- suppressMessages(datajud::datajud_coletar_processos(
    "TJSP", withr::local_tempdir(), 899, NULL, NULL, 1, Inf, Inf, 0, TRUE, FALSE, cliente
  ))
  expect_equal(resultado$metadados$registros, 1)
})

test_that("coleta repete a mesma página após sobrecarga e timeout", {
  esperas <- numeric()
  consultas <- list()
  testthat::local_mocked_bindings(
    aguardar_proxima_pagina = function(pausa) {
      if (pausa > 0) esperas <<- c(esperas, pausa)
    }, .package = "datajud"
  )
  httr2::local_mocked_responses(function(req) {
    consultas <<- append(consultas, list(req$body$data))
    n <- length(consultas)
    if (n == 2) return(httr2::response(status_code = 429, headers = list(`Retry-After` = "65")))
    if (n == 3) return(httr2::response(status_code = 503))
    if (n == 4) rlang::abort("timeout", class = "httr2_failure")
    id <- if (n == 1) "a" else "b"
    dados <- resposta_coleta_ndjson(id, list(list(n, id)), total = 2L)
    if (n == 5) dados$timed_out <- TRUE
    httr2::response(headers = list(`Content-Type` = "application/json"),
                    body = charToRaw(datajud:::serializar_objeto_coleta(dados)))
  })
  x <- datajud::datajud_coletar_processos(
    "TJMG", withr::local_tempdir(), assunto_codigo = 899, size = 1,
    pausa = 0, cliente = datajud::datajud_cliente(chave_publica_teste()),
    verboso = FALSE
  )
  expect_equal(esperas, c(65, 20, 40, 80))
  expect_length(consultas, 6)
  for (i in 3:6) expect_identical(consultas[[i]], consultas[[2]])
  expect_length(x$arquivos, 2)
  expect_equal(x$metadados$registros, 2)
})
