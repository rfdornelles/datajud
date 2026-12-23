# Uma linha atualizável também funciona em consoles sem cursor vertical.
linha_leitura <- function(i, n, registros, segundos, falhas, largura = 80L) {
  fracao <- i / n
  eta <- ceiling(segundos * (n - i) / i)
  tempo <- sprintf("%02.0f:%02.0f", eta %/% 60, eta %% 60)
  taxa <- numero_coleta(round(registros / max(0.001, segundos)))
  percentual <- formatC(100 * fracao, digits = 1, format = "f", decimal.mark = ",")
  texto <- paste0(percentual, "% | ", i, "/", n, " p\u00e1g. | ",
                  numero_coleta(registros), " proc. | ", taxa, "/s | ",
                  "ETA ", tempo, " | ", falhas, " ocorr.")
  tamanho <- max(4L, min(30L, largura - nchar(texto, type = "width") - 4L))
  feitos <- floor(tamanho * fracao)
  paste0("[", strrep("=", feitos), strrep("-", tamanho - feitos), "] ", texto)
}

progresso_leitura <- function(partes, mapa, falhas, dinamico = cli::is_dynamic_tty()) {
  n <- nrow(mapa)
  inicio <- proximo <- proc.time()[["elapsed"]]
  registros <- 0
  id <- NULL
  if (dinamico && n > 1L) {
    id <- cli::cli_status("Iniciando leitura...", .auto_close = FALSE)
  }
  limpar <- function() {
    if (!is.null(id)) {
      cli::cli_status_clear(id)
      id <<- NULL
    }
  }
  pagina <- function(i) {
    p <- partes[[mapa$parte[i]]]
    quantidade <- if (inherits(p, "datajud_coleta")) {
      p$paginas[[mapa$numero[i]]]$registros
    } else length(p$hits)
    registros <<- registros + quantidade
    if (is.null(id)) return(invisible(NULL))
    agora <- proc.time()[["elapsed"]]
    if (agora >= proximo || i == n) {
      linha <- linha_leitura(i, n, registros, agora - inicio, falhas, cli::console_width())
      cli::cli_status_update(id, "{linha}")
      proximo <<- agora + 0.2
    }
  }
  reunir <- function() {
    if (!is.null(id)) cli::cli_status_update(id, "Reunindo {n} p\u00e1ginas em mem\u00f3ria...")
  }
  finalizar <- function() {
    limpar()
    tempo <- proc.time()[["elapsed"]] - inicio
    taxa <- numero_coleta(round(registros / max(tempo, 0.001)))
    unidade <- if (registros == 1) "processo" else "processos"
    cli::cli_alert_success("Leitura conclu\u00edda | {n} p\u00e1gina(s) | {numero_coleta(registros)} {unidade} | {round(tempo, 2)} s | {taxa} processos/s | {falhas} ocorr\u00eancia(s).")
  }
  list(pagina = pagina, reunir = reunir, finalizar = finalizar, limpar = limpar)
}
