# Verificação isolada da chave distribuída, sem a recuperação automática.
verificar_chave_pacote <- function() {
  consultar <- function(chave) {
    cliente <- datajud_cliente(api_key = chave, email = "", timeout = 45, max_tentativas = 1L)
    consulta <- list(size = 0L, query = list(term = list("classe.codigo" = 7L)))
    resposta <- consultar_com_chave(cliente, aux_retorna_endpoint("TJMG"), consulta)
    if (!is.list(resposta$hits$hits) || length(resposta$hits$hits) ||
        isTRUE(resposta$timed_out) || isTRUE(resposta$terminated_early) ||
        isTRUE(resposta[["_shards"]]$failed > 0L)) {
      abortar_resposta_pesquisa("Resposta inesperada no teste da chave.")
    }
    extrair_total_pesquisa(resposta)
    TRUE
  }
  valida <- tryCatch(consultar(DATAJUD_CHAVE_PUBLICA_ATUAL),
                     datajud_erro_autenticacao = function(e) FALSE)
  if (valida) return(NULL)
  nova <- obter_chave_publica_cnj()
  validar_chave_publica(nova)
  if (identical(nova, DATAJUD_CHAVE_PUBLICA_ATUAL)) {
    cli::cli_abort("A Wiki ainda informa a chave recusada.")
  }
  consultar(nova)
  nova
}
