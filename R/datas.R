# Datas das fontes: cada uma escreve de um jeito (o DataJud ate' muda de formato de um
# tribunal para outro: "20261109000000" num, "2020-08-03T15:50:03.000Z" noutro). Aqui
# viram Date (o dia) e POSIXct (o dia e a hora).
#
# A hora fica como o tribunal escreveu, sem conversao de fuso. O "Z" do DataJud nem
# sempre e' UTC: em 29/12/2026, a hora dos movimentos de TJPE, TJSP, TRT6, TRF5 e TJMG
# se concentrava das 9h as 17h, o expediente de Brasilia (com o Z sendo UTC de verdade,
# seria das 12h as 20h); no TRF6, das 13h as 18h. Converter mudaria de dia os
# movimentos de 00h (15% deles em alguns tribunais). Por isso o POSIXct sai no fuso
# fixo de Brasilia, sem horario de verao, que nao deixa hora nenhuma inexistente.
.FUSO_DAS_DATAS <- "Etc/GMT+3"

# O "zero" de data de cada sistema, gravado no lugar da data que falta: 30/12/1899
# (Delphi, Excel, OLE), 01/01/1900 e 01/01/1970 (o inicio da contagem do Unix). Em
# 30/12/2026, o DataJud tinha 2.367.474 processos do TJMG ajuizados em 01/01/1900 e 17
# do TJSP em 30/12/1899; no portal do tribunal, esses processos tem data de verdade
# (juscraper #1598). Viram NA.
.DATAS_DE_ENFEITE <- c("1899-12-30", "1900-01-01", "1970-01-01")

# list(data = Date, data_hora = POSIXct). Formatos: "AAAAMMDDhhmmss", "AAAAMMDD",
# ISO com ou sem hora (o que vier depois dos segundos, fracao ou fuso, fica de fora),
# milissegundos desde 1970 e "DD/MM/AAAA". O resto vira NA, e as datas de enfeite tambem.
.ler_datas <- function(texto) {
  texto <- trimws(as.character(texto))
  quantos <- length(texto)
  dia <- rep(NA_character_, quantos)
  hora <- rep(NA_character_, quantos)

  compacto <- !is.na(texto) & grepl("^[0-9]{8}([0-9]{6})?$", texto)
  dia[compacto] <- paste(substr(texto[compacto], 1, 4), substr(texto[compacto], 5, 6),
                         substr(texto[compacto], 7, 8), sep = "-")
  compacto_com_hora <- compacto & nchar(texto) == 14
  hora[compacto_com_hora] <- paste(substr(texto[compacto_com_hora], 9, 10), substr(texto[compacto_com_hora], 11, 12),
                                   substr(texto[compacto_com_hora], 13, 14), sep = ":")

  iso <- !is.na(texto) & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", texto)
  dia[iso] <- substr(texto[iso], 1, 10)
  iso_com_hora <- iso & grepl("^.{10}[T ][0-9]{2}:[0-9]{2}", texto)
  hora_iso <- sub("^.{10}[T ]([0-9]{2}:[0-9]{2}(:[0-9]{2})?).*$", "\\1", texto[iso_com_hora])
  hora_iso[nchar(hora_iso) == 5] <- paste0(hora_iso[nchar(hora_iso) == 5], ":00")
  hora[iso_com_hora] <- hora_iso

  # Milissegundos desde 1970 ("1474982644000" = 27/09/2016; em 27/12/2026, 5 de 1.000
  # registros do TRE-AM, juscraper #1598). E' como o Elasticsearch do DataJud guarda a
  # data, lendo o texto do tribunal como UTC; o relogio UTC devolve o que ele escreveu.
  milissegundos <- !is.na(texto) & grepl("^[0-9]{13}$", texto)
  instante <- as.POSIXct(as.numeric(texto[milissegundos]) / 1000, origin = "1970-01-01", tz = "UTC")
  dia[milissegundos] <- format(instante, "%Y-%m-%d", tz = "UTC")
  hora[milissegundos] <- format(instante, "%H:%M:%S", tz = "UTC")

  brasileira <- !is.na(texto) & grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}", texto)
  dia[brasileira] <- paste(substr(texto[brasileira], 7, 10), substr(texto[brasileira], 4, 5),
                           substr(texto[brasileira], 1, 2), sep = "-")

  data <- as.Date(dia, format = "%Y-%m-%d")
  data[!is.na(data) & format(data) %in% .DATAS_DE_ENFEITE] <- NA
  data_hora <- as.POSIXct(rep(NA_real_, quantos), origin = "1970-01-01", tz = .FUSO_DAS_DATAS)
  tem_hora <- !is.na(data) & !is.na(hora)
  data_hora[tem_hora] <- as.POSIXct(paste(dia[tem_hora], hora[tem_hora]), format = "%Y-%m-%d %H:%M:%S",
                                    tz = .FUSO_DAS_DATAS)
  list(data = data, data_hora = data_hora)
}

# Date de um vetor que pode ja' ser Date (ou texto de uma versao anterior do RJud).
.como_data <- function(valor) {
  if (inherits(valor, "Date")) return(valor)
  if (is.null(valor) || !length(valor)) return(as.Date(character(0)))
  .ler_datas(valor)$data
}

.data_vazia <- function(quantas = 1L) as.Date(rep(NA_character_, quantas))
.data_hora_vazia <- function(quantas = 1L) {
  as.POSIXct(rep(NA_real_, quantas), origin = "1970-01-01", tz = .FUSO_DAS_DATAS)
}
