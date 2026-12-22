# O pacote não cria objetos nem emite mensagens automaticamente ao ser
# carregado. Informações de uso ficam na documentação e nas funções públicas.

#' @useDynLib datajud, .registration = TRUE
#' @importFrom Rcpp evalCpp
#' @importFrom tibble as_tibble
#' @importFrom rlang .data
NULL
