# Camada de acompanhamento: junta as fontes do MESMO processo numa visao so.

#' Acompanha um processo reunindo as fontes publicas
#'
#' Para um mesmo numero, consulta as fontes escolhidas e devolve um objeto
#' unico. Duas fontes, ambas sem certificado e sem 2FA: DataJud (movimentos) e
#' DJEN (comunicacoes, com o texto da decisao e o link do PDF).
#'
#' @param numero Numero CNJ do processo.
#' @param fontes Quais consultar: subconjunto de c("datajud","djen").
#' @param ... Repassado a `djen_comunicacoes()` (ex. data_inicio).
#' @return Objeto `rjud_processo` com `$dados`, `$movimentos` (linha do tempo
#'   unificada), `$comunicacoes` (texto + link), `$fontes` e `$erros`.
#' @examples
#' \donttest{
#' p <- acompanhar("1234567-89.2024.8.17.0001")
#' p
#' }
#' @export
acompanhar <- function(numero, fontes = c("datajud", "djen"), ...) {
  fontes_a_usar <- intersect(fontes, c("datajud", "djen"))

  dados <- tibble::tibble(numero = .formatar_cnj(numero),
                          tribunal = sigla_por_numero(numero) %||% NA_character_)
  comunicacoes <- tibble::tibble()
  linhas_do_tempo <- list()
  fontes_usadas <- character(0)
  erros <- character(0)

  if ("datajud" %in% fontes_a_usar) {
    resultado_datajud <- tryCatch(datajud_processo(numero),
                                  error = function(e) {erros[["datajud"]] <<- conditionMessage(e); NULL})
    if (!is.null(resultado_datajud)) {
      fontes_usadas <- c(fontes_usadas, "datajud")
      if (nrow(resultado_datajud$dados)) dados <- merge_dados(dados, resultado_datajud$dados)
      if (nrow(resultado_datajud$movimentos)) {
        descricoes <- resultado_datajud$movimentos$descricao
        # mostra o grau na linha do tempo so' quando o processo tem mais de uma
        # instancia (senao mantem a saida enxuta de processo de grau unico)
        graus <- resultado_datajud$movimentos$grau
        if (!is.null(graus) && length(unique(graus[!is.na(graus)])) > 1) {
          marcador_grau <- ifelse(is.na(graus) | !nzchar(graus), "", paste0("[", graus, "] "))
          descricoes <- paste0(marcador_grau, descricoes)
        }
        linhas_do_tempo[["datajud"]] <- tibble::tibble(fonte = "datajud",
                                                       data = resultado_datajud$movimentos$data,
                                                       descricao = descricoes)
      }
    }
  }
  if ("djen" %in% fontes_a_usar) {
    resultado_djen <- tryCatch(djen_comunicacoes(numero = numero, ...),
                               error = function(e) {erros[["djen"]] <<- conditionMessage(e); NULL})
    if (!is.null(resultado_djen) && nrow(resultado_djen)) {
      fontes_usadas <- c(fontes_usadas, "djen")
      comunicacoes <- resultado_djen
      rotulo <- paste0("[comunicacao] ", resultado_djen$tipo %||% "",
                       ifelse(is.na(resultado_djen$documento %||% NA), "", paste0(" - ", resultado_djen$documento)),
                       " - ", resultado_djen$orgao %||% "")
      linhas_do_tempo[["djen"]] <- tibble::tibble(fonte = "djen", data = resultado_djen$data, descricao = rotulo)
    }
  }

  movimentos <- if (length(linhas_do_tempo)) {
    movimentos_unificados <- do.call(rbind, linhas_do_tempo)
    movimentos_unificados <- movimentos_unificados[order(movimentos_unificados$data, decreasing = TRUE), ]
    rownames(movimentos_unificados) <- NULL
    tibble::as_tibble(movimentos_unificados)
  } else tibble::tibble()

  structure(list(numero = .formatar_cnj(numero), dados = dados, movimentos = movimentos,
                 comunicacoes = comunicacoes, fontes = fontes_usadas, erros = erros),
            class = "rjud_processo")
}

# combina duas 1-linhas preenchendo NAs (fontes se complementam)
merge_dados <- function(acumulado, complemento) {
  for (coluna in names(complemento)) {
    valor <- complemento[[coluna]][1]
    if (!is.null(valor) && !is.na(valor) && nzchar(as.character(valor))) {
      if (is.null(acumulado[[coluna]]) || is.na(acumulado[[coluna]][1])) acumulado[[coluna]] <- valor
    }
  }
  acumulado
}

#' Linha do tempo unificada de um processo (atalho)
#'
#' @inheritParams acompanhar
#' @return Uma tibble com fonte, data e descricao (mais recente primeiro).
#' @examples
#' \donttest{
#' movimentacoes("1234567-89.2024.8.17.0001")
#' }
#' @export
movimentacoes <- function(numero, ...) {
  acompanhar(numero, ...)$movimentos
}

#' @export
print.rjud_processo <- function(x, ...) {
  cat("Processo:", x$numero, "\n")
  if (!is.null(x$dados$tribunal)) cat("Tribunal:", x$dados$tribunal[1] %||% "?", "\n")
  if ("classe" %in% names(x$dados) && !is.na(x$dados$classe[1])) cat("Classe:", x$dados$classe[1], "\n")
  cat("Fontes:", paste(x$fontes %||% "-", collapse = ", "), "\n")
  qtd_movimentos <- if (!is.null(x$movimentos)) nrow(x$movimentos) else 0
  qtd_comunicacoes <- if (!is.null(x$comunicacoes)) nrow(x$comunicacoes) else 0
  cat(sprintf("Movimentos: %d | Comunicacoes (DJEN): %d\n", qtd_movimentos, qtd_comunicacoes))
  if (qtd_movimentos) {
    cat("\nUltimos movimentos:\n")
    ultimos <- utils::head(x$movimentos, 5)
    for (indice in seq_len(nrow(ultimos))) {
      cat(sprintf("  [%s] %s: %s\n", ultimos$fonte[indice], substr(ultimos$data[indice] %||% "", 1, 10),
                  substr(ultimos$descricao[indice] %||% "", 1, 90)))
    }
  }
  if (length(x$erros)) {
    cat("\nFontes com erro:\n")
    for (fonte in names(x$erros)) cat(sprintf("  %s: %s\n", fonte, substr(x$erros[[fonte]], 1, 120)))
  }
  invisible(x)
}
