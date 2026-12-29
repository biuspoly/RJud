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

.so_digitos <- function(texto) gsub("\\D", "", texto %||% "")

.formatar_cnj <- function(numero) {
  digitos <- .so_digitos(numero)
  if (nchar(digitos) != 20) return(numero)
  sprintf("%s-%s.%s.%s.%s.%s",
          substr(digitos, 1, 7), substr(digitos, 8, 9), substr(digitos, 10, 13),
          substr(digitos, 14, 14), substr(digitos, 15, 16), substr(digitos, 17, 20))
}

# tira o que nao pode em nome de arquivo (Windows inclusive) e encurta
.nome_arquivo_seguro <- function(texto, limite = 60) {
  texto <- gsub('[\\\\/:*?"<>|\r\n\t]+', " ", texto %||% "")
  texto <- trimws(gsub("\\s+", " ", texto))
  texto <- substr(texto, 1, limite)
  if (!nzchar(texto)) "arquivo" else texto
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

# codigo TR da Justica Eleitoral (segmento J = 6) -> UF do TRE. Mesma ordem da
# Estadual, com 07 = DF.
.UF_DO_TRE <- c(
  "01" = "AC", "02" = "AL", "03" = "AP", "04" = "AM", "05" = "BA",
  "06" = "CE", "07" = "DF", "08" = "ES", "09" = "GO", "10" = "MA",
  "11" = "MT", "12" = "MS", "13" = "MG", "14" = "PA", "15" = "PB",
  "16" = "PR", "17" = "PE", "18" = "PI", "19" = "RJ", "20" = "RN",
  "21" = "RS", "22" = "RO", "23" = "RR", "24" = "SC", "25" = "SE",
  "26" = "SP", "27" = "TO"
)

#' Infere a sigla do tribunal pelo numero unico CNJ
#'
#' E' o tribunal que o numero diz. O processo da Justica Federal de Minas Gerais
#' de antes de 19/08/2022 tem numero do TRF1 (`4.01.38xx`) e hoje tramita no
#' TRF6: aqui sai `"TRF1"`, mas [datajud_processo()] e [acompanhar()] procuram
#' esses processos nos dois tribunais.
#'
#' @param numero Numero no padrao NNNNNNN-DD.AAAA.J.TR.OOOO (formatado ou nao).
#' @return A sigla (ex. "TJPE", "TRF5", "TRT6", "TRE-PA") ou NULL se nao reconhecer.
#' @examples
#' sigla_por_numero("1234567-89.2024.8.17.0001")
#' @export
sigla_por_numero <- function(numero) {
  digitos <- .so_digitos(numero)
  if (nchar(digitos) != 20) return(NULL)
  segmento <- substr(digitos, 14, 14)
  codigo_tribunal <- substr(digitos, 15, 16)
  if (segmento == "8") return(unname(.ESTADUAL[codigo_tribunal]))
  if (segmento == "4") return(paste0("TRF", as.integer(codigo_tribunal)))
  if (segmento == "5") return(paste0("TRT", as.integer(codigo_tribunal)))
  # "TRE-PA", como o DataJud (api_publica_tre-pa) e o DJEN escrevem.
  if (segmento == "6") {
    uf <- .UF_DO_TRE[codigo_tribunal]
    return(if (is.na(uf)) NULL else paste0("TRE-", unname(uf)))
  }
  if (segmento %in% c("1", "2", "3")) return(c("1" = "STF", "2" = "CNJ", "3" = "STJ")[[segmento]])
  NULL
}

# alias usado pela API Publica do DataJud (ex. "api_publica_tjpe")
.datajud_alias <- function(numero) {
  sigla <- sigla_por_numero(numero)
  if (is.null(sigla)) return(NULL)
  paste0("api_publica_", tolower(sigla))
}

# A Justica Federal de Minas Gerais era do TRF1 e passou ao TRF6, instalado em
# 19/08/2022 (Lei 14.226/2021). Os processos mantiveram o numero, que continua dizendo
# TRF1: segmento 4, tribunal 01 e unidade de origem 38xx, a Secao Judiciaria de Minas
# no TRF1. Em 29/12/2026, de 15 desses numeros, 12 so' estavam no DataJud do TRF6 e 3
# estavam nos dois, com o andamento do TRF1 parado em 2022 e o do TRF6 ate' 2026.
# Os que comecaram no 2o grau (4.01.0000) e nas turmas recursais nao dizem o estado.
.MINAS_NO_TRF1 <- "40138"

.da_justica_federal_de_minas <- function(numero) {
  digitos <- .so_digitos(numero)
  nchar(digitos) == 20 && substr(digitos, 14, 18) == .MINAS_NO_TRF1
}

# Os tribunais que podem ter o processo, na ordem de procurar: o que o numero diz e,
# para a Justica Federal de Minas, o TRF6 antes do TRF1.
.tribunais_do_numero <- function(numero) {
  if (.da_justica_federal_de_minas(numero)) return(c("TRF6", "TRF1"))
  sigla <- sigla_por_numero(numero)
  if (is.null(sigla)) character(0) else sigla
}

.datajud_aliases <- function(numero) {
  siglas <- .tribunais_do_numero(numero)
  if (!length(siglas)) return(character(0))
  paste0("api_publica_", tolower(siglas))
}

# Tribunal superior que recebe o recurso de cada segmento (J) da Justica. O numero
# do processo nao muda quando ele sobe, entao a busca la' e' pelo mesmo numero.
.SUPERIOR_DO_SEGMENTO <- c("4" = "STJ", "8" = "STJ", "5" = "TST", "6" = "TSE")

# alias do superior no DataJud (ex. "api_publica_stj"), ou NULL se o segmento nao tem
.datajud_alias_superior <- function(numero) {
  digitos <- .so_digitos(numero)
  if (nchar(digitos) != 20) return(NULL)
  sigla <- .SUPERIOR_DO_SEGMENTO[substr(digitos, 14, 14)]
  if (is.na(sigla)) return(NULL)
  paste0("api_publica_", tolower(unname(sigla)))
}
