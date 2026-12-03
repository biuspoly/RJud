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
#' p <- acompanhar("0086189-07.2024.8.17.2001")
#' p
#' }
#' @export
acompanhar <- function(numero, fontes = c("datajud", "djen"), ...) {
  usar <- intersect(fontes, c("datajud", "djen"))

  dados <- tibble::tibble(numero = .formatar_cnj(numero),
                          tribunal = sigla_por_numero(numero) %||% NA_character_)
  comunicacoes <- tibble::tibble()
  linha <- list()
  usadas <- character(0)
  erros <- character(0)

  if ("datajud" %in% usar) {
    r <- tryCatch(datajud_processo(numero), error = function(e) {erros[["datajud"]] <<- conditionMessage(e); NULL})
    if (!is.null(r)) {
      usadas <- c(usadas, "datajud")
      if (nrow(r$dados)) dados <- merge_dados(dados, r$dados)
      if (nrow(r$movimentos)) {
        desc <- r$movimentos$descricao
        # mostra o grau na linha do tempo so' quando o processo tem mais de uma
        # instancia (senao mantem a saida enxuta de processo de grau unico)
        g <- r$movimentos$grau
        if (!is.null(g) && length(unique(g[!is.na(g)])) > 1) {
          tag <- ifelse(is.na(g) | !nzchar(g), "", paste0("[", g, "] "))
          desc <- paste0(tag, desc)
        }
        linha[["datajud"]] <- tibble::tibble(fonte = "datajud", data = r$movimentos$data,
                                             descricao = desc)
      }
    }
  }
  if ("djen" %in% usar) {
    r <- tryCatch(djen_comunicacoes(numero = numero, ...), error = function(e) {erros[["djen"]] <<- conditionMessage(e); NULL})
    if (!is.null(r) && nrow(r)) {
      usadas <- c(usadas, "djen")
      comunicacoes <- r
      rotulo <- paste0("[comunicacao] ", r$tipo %||% "",
                       ifelse(is.na(r$documento %||% NA), "", paste0(" - ", r$documento)),
                       " - ", r$orgao %||% "")
      linha[["djen"]] <- tibble::tibble(fonte = "djen", data = r$data, descricao = rotulo)
    }
  }

  movimentos <- if (length(linha)) {
    mv <- do.call(rbind, linha)
    mv <- mv[order(mv$data, decreasing = TRUE), ]
    rownames(mv) <- NULL
    tibble::as_tibble(mv)
  } else tibble::tibble()

  structure(list(numero = .formatar_cnj(numero), dados = dados, movimentos = movimentos,
                 comunicacoes = comunicacoes, fontes = usadas, erros = erros),
            class = "rjud_processo")
}

# combina duas 1-linhas preenchendo NAs (fontes se complementam)
merge_dados <- function(a, b) {
  for (col in names(b)) {
    v <- b[[col]][1]
    if (!is.null(v) && !is.na(v) && nzchar(as.character(v))) {
      if (is.null(a[[col]]) || is.na(a[[col]][1])) a[[col]] <- v
    }
  }
  a
}

#' Linha do tempo unificada de um processo (atalho)
#'
#' @inheritParams acompanhar
#' @return Uma tibble com fonte, data e descricao (mais recente primeiro).
#' @examples
#' \donttest{
#' movimentacoes("0086189-07.2024.8.17.2001")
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
  nm <- if (!is.null(x$movimentos)) nrow(x$movimentos) else 0
  nc <- if (!is.null(x$comunicacoes)) nrow(x$comunicacoes) else 0
  cat(sprintf("Movimentos: %d | Comunicacoes (DJEN): %d\n", nm, nc))
  if (nm) {
    cat("\nUltimos movimentos:\n")
    topo <- utils::head(x$movimentos, 5)
    for (i in seq_len(nrow(topo))) {
      cat(sprintf("  [%s] %s: %s\n", topo$fonte[i], substr(topo$data[i] %||% "", 1, 10),
                  substr(topo$descricao[i] %||% "", 1, 90)))
    }
  }
  if (length(x$erros)) {
    cat("\nFontes com erro:\n")
    for (f in names(x$erros)) cat(sprintf("  %s: %s\n", f, substr(x$erros[[f]], 1, 120)))
  }
  invisible(x)
}
