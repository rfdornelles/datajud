pasta_exemplo <- function() system.file("extdata", "exemplo-coleta", package = "datajud")

resposta_interface <- function(ids, numeros = rep("00000000020208130000", length(ids)),
                               total = length(ids), relacao = "eq") {
  hits <- lapply(seq_along(ids), function(i) {
    list("_source" = list(id = ids[i], numeroProcesso = numeros[i]), sort = list(i, ids[i]))
  })
  list(hits = list(total = list(value = total, relation = relacao), hits = hits))
}

test_that("apenas duas funções públicas e orientação sem chamadas à rede", {
  expect_setequal(getNamespaceExports("datajud"), c("datajud_baixar", "datajud_ler"))
  local_mocked_bindings(requisitar_api_datajud = function(...) stop("rede"), .package = "datajud")
  expect_message(datajud_baixar(), "tribunal")
  expect_message(datajud_ler(), "catálogo")
  expect_error(datajud_baixar(assunto = 13390), "todos")
  expect_error(datajud_baixar("TJMG", assunto = "saúde"), "datajud_ler")
  expect_error(datajud_baixar("TJMG", assunto = "inexistente XYZ XYZ"), "código")
  expect_error(datajud_baixar("TJMG", assunto = ""), "código")
  expect_error(datajud_baixar("TJMG", assunto = 13390, cliente = list(tempo = 2)), "lista")
  expect_error(datajud_baixar("TJMG", assunto = 13390, max_active = Inf), "finito")
  expect_error(datajud_baixar(processo = 123), "texto")
  expect_error(datajud_baixar(processo = "x", classe = 7), "separadamente")
  expect_error(datajud_baixar("todos", processo = "0000000-00.2020.8.13.0000"), "sigla")
  expect_error(datajud_baixar(c("TJMG","TJSP"), processo = "0000000-00.2020.8.13.0000"), "tribunal")
  expect_error(datajud_baixar(NA, assunto = 7), "siglas")
  expect_error(datajud_baixar(c("todos", "TJMG"), assunto = 7), "sozinho")
  expect_error(datajud_ler(pasta_exemplo(), catalogo = "classes"), "omita")
  expect_error(datajud_ler(pasta_exemplo(), seed = -1), "seed")
  expect_error(datajud_ler(123), "resultado")
  expect_length(resolver_siglas(c("tjmg", "TJMG")), 1)
  expect_gt(length(resolver_siglas("todos")), 10)
  expect_equal(resolver_tpu("procedimento comum civel", "classes"), 7)
  expect_equal(resolver_tpu("13390", "assuntos"), 13390)
  expect_message(a <- datajud_ler(catalogo = "assuntos", busca = 13390), "Catálogo local")
  expect_true(nzchar(a$nome_pai[1]))
  expect_message(datajud_ler(catalogo = "classes", busca = "xxxxxzzzzz"), "trecho menor")
  expect_equal(datajud_ler(catalogo = "tribunais", busca = "minas gerais", verboso = FALSE)$sigla[1], "tjmg")
  expect_equal(datajud_ler(catalogo = "tribunais", busca = "estadual", verboso = FALSE)$sigla,
               datajud_listar_tribunais("estadual")$sigla)
  expect_equal(datajud_ler(catalogo = "tribunais", verboso = FALSE), datajud_listar_tribunais())
})

test_that("amostra informa o limite global, consulta na ordem e preserva a seed", {
  tamanhos <- integer()
  local_mocked_bindings(requisitar_api_datajud = function(cliente, endpoint, query) {
    tamanhos <<- c(tamanhos, query$size)
    expect_identical(cliente$timeout, 12)
    expect_false(cliente$retentar)
    resposta_interface(paste0("id", length(tamanhos), "-", seq_len(query$size)), total = 10000, relacao = "gte")
  }, .package = "datajud")
  withr::local_seed(45)
  anterior <- .Random.seed
  expect_message(x <- datajud_baixar(c("TJMG","TJSP","TJAC"), assunto = 13390, pausa = 0,
    tamanho_pagina = 60, cliente = list(timeout = 12)), "AMOSTRA")
  expect_identical(.Random.seed, anterior)
  expect_equal(tamanhos, c(60, 40))
  expect_null(x$pasta)
  expect_s3_class(x, "datajud_download")
  expect_message(print(x), "Amostra")
  expect_equal(nrow(datajud_ler(x, verboso = FALSE)), 100)
  expect_equal(nrow(datajud_ler(x, tribunal = "tjmg", verboso = FALSE)), 60)
  expect_identical(datajud_ler(x, tipo = "resumo")$relacao, c("gte","gte"))
  expect_equal(nrow(datajud_ler(x$partes[[1]], verboso = FALSE)), 60)
})

test_that("CNJ preserva zeros, deduplica a entrada e relata ausentes e divergências", {
  numeros <- sprintf("000000%d0020208130000", 1:4)
  local_mocked_bindings(requisitar_api_datajud = function(cliente, endpoint, query) {
    n <- query$query$match$numeroProcesso
    expect_true(all(c("id", "numeroProcesso", "grau") %in% query[["_source"]]))
    if (n == numeros[1]) return(resposta_interface(c("a","b"), c(n, n)))
    if (n == numeros[2]) return(resposta_interface(character()))
    if (n == numeros[3]) return(resposta_interface("c", numeros[1]))
    abortar_status_http(400L)
  }, .package = "datajud")
  x <- datajud_baixar(processo = c(numeros, numeros[1]), campos = "grau", pausa = 0)
  expect_identical(datajud_ler(x, verboso = FALSE)$id, c("a","b"))
  expect_identical(x$falhas$tipo, c("ausente","erro","erro"))
  expect_identical(x$falhas$processo, numeros[-1])
  expect_equal(nrow(datajud_ler(x, tipo = "falhas", tribunal = "TJMG")), 3)
  expect_error(datajud_baixar(processo = numeros[3], campos = "grau"), "diferente")
  destino <- withr::local_tempdir()
  y <- datajud_baixar(processo = numeros, campos = "grau", pasta = destino, tudo = TRUE,
                      max_active = 1, pausa = 0, verboso = FALSE)
  expect_equal(y$falhas$tipo, x$falhas$tipo)
  expect_equal(datajud_ler(destino, tipo = "falhas"), y$falhas)
  expect_message(datajud_ler(destino), "ocorrência")
  expect_equal(datajud_ler(destino, verboso = FALSE)$id, c("a","b"))
})

test_that("páginas selecionadas têm ordem estável, lotes e RNG local", {
  d <- pasta_exemplo()
  expect_message(x <- datajud_ler(d), "Memória disponível")
  expect_equal(nrow(x), 2)
  expect_equal(datajud_ler(d, paginas = c(2,1), colunas = "id", verboso = FALSE)$id, rev(x$id))
  expect_equal(nrow(datajud_ler(d, tipo = "assuntos", verboso = FALSE)), 3)
  expect_equal(datajud_ler(d, tipo = "movimentos", verboso = FALSE)$id, x$id[1])
  expect_length(datajud_ler(d, tipo = "bruto", verboso = FALSE), 2)
  expect_equal(datajud_ler(d, tipo = "resumo")$registros, 2)
  expect_equal(nrow(datajud_ler(d, tribunal = "TJMG", verboso = FALSE)), 0)
  expect_equal(nrow(datajud_ler(datajud_abrir_coleta(d), verboso = FALSE)), 2)
  expect_error(datajud_ler(d, paginas = 3), "existentes")
  expect_error(datajud_ler(d, colunas = "xyz"), "disponíveis")
  expect_error(datajud_ler(d, por_pagina = 3), "função")
  withr::local_seed(412)
  antes <- .Random.seed
  vals <- datajud_ler(d, por_pagina = function(x) runif(nrow(x)), verboso = FALSE)
  expect_identical(.Random.seed, antes)
  expect_identical(unlist(vals), withr::with_seed(123L, runif(2)))
  expect_error(datajud_ler(d, por_pagina = function(x) stop("parou"), verboso = FALSE), "parou")
  expect_identical(.Random.seed, antes)
  local_mocked_bindings(memoria_disponivel = function() NA_real_, .package = "datajud")
  expect_message(datajud_ler(d), "Continuando")
  expect_match(formatar_memoria(2^30), "GiB")
})

test_that("verificação seletiva não abre o conteúdo das demais páginas", {
  destino <- withr::local_tempdir()
  file.copy(list.files(pasta_exemplo(), full.names = TRUE), destino)
  cat("corrompido", file = file.path(destino, "pagina-000002.ndjson"), append = TRUE)
  expect_equal(nrow(datajud_ler(destino, paginas = 1, verboso = FALSE)), 1)
  expect_error(datajud_ler(destino, paginas = 2), class = "datajud_erro_coleta_integridade")
})

test_that("amostra salva retoma o mesmo cursor inclusive com gte", {
  destino <- withr::local_tempdir()
  chamadas <- 0L
  local_mocked_bindings(requisitar_api_datajud = function(cliente, endpoint, query) {
    chamadas <<- chamadas + 1L
    if (chamadas == 1L) return(resposta_interface("a", relacao = "gte"))
    expect_true(cliente$retentar)
    if (chamadas == 2L) {
      expect_equal(as.list(unclass(query$search_after)), list(1, "a"))
      return(resposta_interface("b", relacao = "gte"))
    }
    resposta_interface(character(), relacao = "gte")
  }, .package = "datajud")
  baixar <- function(tudo) datajud_baixar("TJMG", assunto = 13390, pasta = destino,
    tudo = tudo, pausa = 0, tamanho_pagina = 1, verboso = FALSE)
  expect_equal(baixar(FALSE)$partes[[1]]$metadados$registros, 1)
  x <- baixar(TRUE)
  expect_equal(chamadas, 3)
  expect_equal(datajud_ler(x, verboso = FALSE)$id, c("a","b"))
  expect_error(baixar(FALSE), "excede")
  expect_equal(baixar(TRUE)$partes[[1]]$paginas, x$partes[[1]]$paginas)
  expect_equal(chamadas, 3)
})

test_that("partições cobrem exatamente os dias solicitados e independem das sessões", {
  destino <- withr::local_tempdir()
  intervalos <- list()
  local_mocked_bindings(requisitar_api_datajud = function(cliente, endpoint, query) {
    intervalo <- query$query$bool$filter[[2]]$range$dataAjuizamento
    intervalos[[length(intervalos) + 1L]] <<- intervalo
    resposta_interface(intervalo$gte)
  }, .package = "datajud")
  coletar <- function(n, ate = "2024-03-04") datajud_baixar("TJMG", classe = 7,
    ajuizamento_de = "2024-02-27", ajuizamento_ate = ate,
    pasta = destino, tudo = TRUE, pausa = 0, max_active = n, verboso = FALSE)
  x <- coletar(1)
  expect_length(intervalos, 4)
  expect_identical(intervalos[[1]]$gte, "2024-02-27T00:00:00Z")
  expect_identical(intervalos[[4]]$lt, "2024-03-05T00:00:00Z")
  for (i in 1:3) expect_identical(intervalos[[i]]$lt, intervalos[[i + 1L]]$gte)
  expect_identical(datajud_ler(destino, verboso = FALSE), datajud_ler(x, verboso = FALSE))
  expect_equal(length(coletar(3)$partes), 4)
  expect_length(intervalos, 4)
  expect_error(coletar(1, "2024-03-06"), class = "datajud_erro_coleta_incompativel")
  expect_length(dividir_periodos(list(1), "2024-01-01","2024-01-01"), 1)
  caminho <- file.path(destino, "indice-datajud.json")
  idx <- ler_indice_download(caminho)
  idx$partes[[1]]$nome <- "../externo"
  salvar_manifesto_coleta(idx, caminho)
  expect_error(datajud_ler(destino), class = "datajud_erro_coleta_integridade")
})

test_that("download usa a pasta automática e retoma sem consultar a rede", {
  withr::local_dir(withr::local_tempdir())
  n <- 0
  local_mocked_bindings(requisitar_api_datajud = function(...) {
    n <<- n + 1
    resposta_interface("teste")
  }, .package = "datajud")
  expect_message(x <- datajud_baixar("TJMG", assunto = 13390, tudo = TRUE), "Um cursor")
  expect_message(print(x), "Pasta")
  y <- datajud_baixar("TJMG", assunto = 13390, tudo = TRUE, verboso = FALSE)
  expect_true(dir.exists(x$pasta))
  expect_identical(x$pasta, y$pasta)
  expect_equal(n, 1)
})

test_that("429 reduz vagas até uma e dez páginas liberam uma vaga", {
  estado <- c(limite = 4, sucessos = 0)
  for (valor in c(2, 1, 1)) {
    estado <- ajustar_concorrencia(estado, "limite", 4)
    expect_equal(estado[[1]], valor)
  }
  for (i in 1:10) estado <- ajustar_concorrencia(estado, "pagina", 4)
  expect_equal(estado, c(limite = 2, sucessos = 0))
})

test_that("períodos têm cursores paralelos independentes e retomáveis", {
  pasta <- servidor_coleta("TJMG", delay = 0.01)
  destino <- withr::local_tempdir()
  baixar <- function() datajud_baixar("TJMG", assunto = 13390, tudo = TRUE,
    pasta = destino, tamanho_pagina = 1, pausa = 0, verboso = FALSE,
    ajuizamento_de = "2024-02-28", ajuizamento_ate = "2024-02-29", max_active = 2)
  x <- baixar()
  expect_equal(nrow(datajud_ler(x, tipo = "resumo")), 2)
  expect_equal(datajud_ler(baixar(), tipo = "resumo")$registros, c(2, 2))
  expect_equal(nrow(utils::read.table(file.path(pasta, "log"))), 4)
})

test_that("códigos em texto e inteiros coexistem na leitura de várias páginas", {
  pagina <- function(id, codigo) {
    hit <- list("_source" = list(id = id, classe = list(codigo = codigo),
      assuntos = list(list(codigo = codigo)), movimentos = list(list(codigo = codigo))),
      sort = list(1, id))
    novo_datajud_resultado(list(hits = list(hits = list(hit),
      total = list(value = 1L, relation = "eq"))), "TJMG", list())
  }
  x <- novo_download(list(pagina("a", 7L), pagina("b", " 008 ")), NULL, FALSE)
  expect_equal(datajud_ler(x, verboso = FALSE)$classe_tpu, c(7, 8))
  expect_equal(datajud_ler(x, "movimentos", verboso = FALSE)$codigo_tpu, c(7, 8))
  expect_equal(datajud_ler(x, "assuntos", verboso = FALSE)$codigo, c(7, 8))
  expect_identical(datajud_ler(x, "bruto", verboso = FALSE)[[2]][["_source"]]$classe$codigo, " 008 ")
  expect_warning(v <- campo_codigo(list(list(codigo = "x"), list(codigo = 7L),
    list(codigo = ""), list()), "codigo"), "Usando NA")
  expect_equal(v, c(NA, 7, NA, NA))
})

test_that("datas alternativas em UTC e datas inválidas preservam as linhas", {
  expect_warning(x <- datas_utc(c("2024-01-01T14:00:00Z", "31/12/2024", "incorreta", "")), "Datas sem")
  expect_equal(format(x, "%Y-%m-%d %H:%M:%S", tz = "UTC"), c("2024-01-01 14:00:00", "2024-12-31 00:00:00", NA, NA))
})

test_that("painel calcula a taxa por processo e o tempo por página", {
  linha <- linha_leitura(2L, 4L, 120, 6, 1L)
  expect_match(linha, "50,0% .*2/4.*120 proc.*20/s.*00:06.*1 ocorr")
  expect_match(linha_leitura(4L, 4L, 150, 10, 0L), "100,0%.*00:00")
  pasta <- pasta_exemplo()
  expect_message(x <- datajud_ler(pasta, "movimentos", por_pagina = nrow), "2 processos")
  expect_equal(sum(unlist(x)), 1)
  expect_silent(datajud_ler(pasta, verboso = FALSE))
  expect_message(datajud_ler(pasta, paginas = 2L, tipo = "bruto"), "1 processo")
})

test_that("painel dinâmico encerra inclusive em erro de callback", {
  withr::local_options(cli.dynamic = TRUE)
  pasta <- pasta_exemplo()
  expect_error(datajud_ler(pasta, por_pagina = function(x) stop("interrompido")), "interrompido")
  expect_equal(nrow(datajud_ler(pasta)), 2)
})
