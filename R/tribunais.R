# Utilitarios de numeracao CNJ e alias do DataJud.

`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
}

# Mensagem de progresso, so' quando progresso = TRUE. Formato uniforme "[i/n] ..."
# nas funcoes que iteram (varrer janelas, varias partes, lote). Vai para stderr
# (message), entao da' para silenciar com suppressMessages().
.passo <- function(progresso, i, n, texto) {
  if (isTRUE(progresso)) message(sprintf("[%d/%d] %s", i, n, texto))
}

.so_digitos <- function(x) gsub("\\D", "", x %||% "")

.formatar_cnj <- function(x) {
  d <- .so_digitos(x)
  if (nchar(d) != 20) return(x)
  sprintf("%s-%s.%s.%s.%s.%s",
          substr(d, 1, 7), substr(d, 8, 9), substr(d, 10, 13),
          substr(d, 14, 14), substr(d, 15, 16), substr(d, 17, 20))
}

# tira o que nao pode em nome de arquivo (Windows inclusive) e encurta
.nome_arquivo_seguro <- function(x, max = 60) {
  x <- gsub('[\\\\/:*?"<>|\r\n\t]+', " ", x %||% "")
  x <- trimws(gsub("\\s+", " ", x))
  x <- substr(x, 1, max)
  if (!nzchar(x)) "arquivo" else x
}

# codigo TR da Justica Estadual (segmento J = 8) -> sigla
.ESTADUAL <- c(
  "01" = "TJAC", "02" = "TJAL", "03" = "TJAP", "04" = "TJAM", "05" = "TJBA",
  "06" = "TJCE", "07" = "TJDFT", "08" = "TJES", "09" = "TJGO", "10" = "TJMA",
  "11" = "TJMT", "12" = "TJMS", "13" = "TJMG", "14" = "TJPA", "15" = "TJPB",
  "16" = "TJPR", "17" = "TJPE", "18" = "TJPI", "19" = "TJRJ", "20" = "TJRN",
  "21" = "TJRS", "22" = "TJRO", "23" = "TJRR", "24" = "TJSC", "25" = "TJSE",
  "26" = "TJSP", "27" = "TJTO"
)

#' Infere a sigla do tribunal pelo numero unico CNJ
#'
#' @param numero Numero no padrao NNNNNNN-DD.AAAA.J.TR.OOOO (formatado ou nao).
#' @return A sigla (ex. "TJPE", "TRF5", "TRT6") ou NULL se nao reconhecer.
#' @examples
#' sigla_por_numero("1234567-89.2024.8.17.0001")
#' @export
sigla_por_numero <- function(numero) {
  d <- .so_digitos(numero)
  if (nchar(d) != 20) return(NULL)
  j <- substr(d, 14, 14)
  tr <- substr(d, 15, 16)
  if (j == "8") return(unname(.ESTADUAL[tr]))
  if (j == "4") return(paste0("TRF", as.integer(tr)))
  if (j == "5") return(paste0("TRT", as.integer(tr)))
  if (j == "6") return(paste0("TRE", tr))
  if (j %in% c("1", "2", "3")) return(c("1" = "STF", "2" = "CNJ", "3" = "STJ")[[j]])
  NULL
}

# alias usado pela API Publica do DataJud (ex. "api_publica_tjpe")
.datajud_alias <- function(numero) {
  s <- sigla_por_numero(numero)
  if (is.null(s)) return(NULL)
  paste0("api_publica_", tolower(s))
}
