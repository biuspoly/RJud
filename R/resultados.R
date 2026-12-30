# Resultado do julgamento pelos movimentos do DataJud, pela arvore de movimentos do CNJ
# (TPU). A lista de codigos segue a do juscraper (tabela_resultados, PR #1592, licenca
# MIT), conferida codigo a codigo na TPU que vem no pacote (versao de 05/11/2026): todos
# existem e ficam no ramo "Julgamento" (193).

# Resultado -> os codigos que o registram. O codigo leva junto os que estao abaixo dele
# na arvore (ex.: 442, "Seguranca", abaixo de 210, "Concessao", e' "Concedido").
.CODIGOS_DO_RESULTADO <- list(
  # O pedido. O pedido contraposto nao conta: vale o que se decidiu do pedido do autor.
  "Procedente" = c("219", "11401", "11402", "11403", "11795", "12329", "15211", "15212"),
  "Procedente em parte" = c("221", "11404", "11405", "11406", "12330", "15213", "15214"),
  "Improcedente" = c("220", "11407", "11408", "11409", "12331"),
  "Acordo" = c("466", "12615", "14099"),
  "Ren\u00fancia" = c("455", "12617"),
  "Prescri\u00e7\u00e3o ou decad\u00eancia" = "471",
  "Sem resolu\u00e7\u00e3o do m\u00e9rito" = c("228", "456", "12319"),
  "Extin\u00e7\u00e3o da execu\u00e7\u00e3o" = "196",
  # Mandado de seguranca, habeas corpus e outros pedidos que se concedem ou denegam.
  "Concedido" = "210",
  "Concedido em parte" = "214",
  "Denegado" = "212",
  # Processo penal. A condenacao sai como "Procedente", o nome que a tabela lhe da'.
  "Absolvi\u00e7\u00e3o sum\u00e1ria" = c("11876", "11877"),
  "Extin\u00e7\u00e3o da punibilidade" = "973",
  # O recurso, inclusive o agravo julgado junto com o recurso especial (12433).
  "Provido" = c("237", "240", "972", "12434", "12439", "12443"),
  "Provido em parte" = c("238", "241", "12438"),
  "N\u00e3o provido" = c("239", "242", "901", "12435", "12440"),
  "N\u00e3o conhecido" = c("235", "12436", "12458"),
  "Seguimento negado" = "236",
  "Prejudicado" = c("230", "12459")
)

# Julgamentos que nao dizem o resultado do processo: so' entram em demais_resultados.
.JULGAMENTOS_SEM_RESULTADO_PROPRIO <- c(
  "198", "200", "871", "15408", # embargos de declaracao
  "10953",                      # pronuncia: manda o processo ao juri
  "12187",                      # homologacao de decisao de juiz leigo
  "12475"                       # habeas corpus de oficio: vem junto com o resultado do recurso
)

.CODIGO_DO_JULGAMENTO <- "193"
.CODIGO_SEM_RESOLUCAO_DO_MERITO <- "218"

# O resultado de cada codigo: o dele ou o do mais proximo acima dele no ramo
# "Julgamento"; NA fora do ramo ou sem categoria (ex.: decretacao de falencia).
.resultado_dos_codigos <- function(codigos) {
  resultado_por_codigo <- stats::setNames(rep(names(.CODIGOS_DO_RESULTADO), lengths(.CODIGOS_DO_RESULTADO)),
                                          unlist(.CODIGOS_DO_RESULTADO, use.names = FALSE))
  pai_do_codigo <- stats::setNames(.TPU_MOVIMENTOS$codigo_pai, .TPU_MOVIMENTOS$codigo)
  resultados <- rep(NA_character_, length(codigos))
  for (indice in seq_along(codigos)) {
    codigo <- as.character(codigos[indice])
    # "Sem Resolucao de Merito" sem dizer o motivo; os de baixo dele julgam outras coisas.
    if (!is.na(codigo) && codigo == .CODIGO_SEM_RESOLUCAO_DO_MERITO) {
      resultados[indice] <- resultado_por_codigo[["456"]]
      next
    }
    while (!is.na(codigo) && codigo != .CODIGO_DO_JULGAMENTO && codigo %in% names(pai_do_codigo)) {
      if (codigo %in% names(resultado_por_codigo)) {
        resultados[indice] <- resultado_por_codigo[[codigo]]
        break
      }
      codigo <- pai_do_codigo[[codigo]]
    }
  }
  resultados
}

#' Resultado do julgamento pelos movimentos do DataJud
#'
#' Diz como o processo foi julgado (procedente, improcedente, acordo, provido...)
#' em cada instancia, pelos movimentos que o tribunal registrou no DataJud e pela
#' tabela de movimentos do CNJ (ver [tpu_movimentos()]). E' o que o tribunal
#' registrou, e nao a leitura da decisao:
#' - com mais de um julgamento na mesma instancia, `resultado` e' o do primeiro;
#'   os outros ficam em `demais_resultados`, com a data. A sentenca pode ter sido
#'   anulada depois, e confira `demais_resultados` antes de contar;
#' - os embargos de declaracao, a pronuncia, a homologacao de decisao de juiz
#'   leigo e o habeas corpus de oficio nao dizem o resultado do processo e so'
#'   aparecem em `demais_resultados`;
#' - instancia sem movimento de julgamento sai com `resultado` `NA`, o que nao
#'   quer dizer improcedente nem pendente: o DataJud pode nao ter o movimento;
#' - julgamento sem categoria (ex. decretacao de falencia, contas eleitorais) sai
#'   com `resultado` `NA` e com `codigo` e `descricao` preenchidos.
#'
#' Os resultados possiveis sao: do pedido, "Procedente", "Procedente em parte",
#' "Improcedente", "Acordo", "Renuncia", "Prescricao ou decadencia", "Sem
#' resolucao do merito" e "Extincao da execucao"; de mandado de seguranca, habeas
#' corpus e semelhantes, "Concedido", "Concedido em parte" e "Denegado"; do
#' processo penal, "Absolvicao sumaria" e "Extincao da punibilidade" (a
#' condenacao sai como "Procedente"); do recurso, "Provido", "Provido em parte",
#' "Nao provido", "Nao conhecido", "Seguimento negado" e "Prejudicado" (com os
#' acentos).
#'
#' @param processo Numero CNJ do processo (consulta o DataJud com
#'   [datajud_processo()]), o resultado de [datajud_processo()] ou uma tabela de
#'   movimentos com a coluna `codigo` (e, se tiver, `grau`, `tribunal`, `data`,
#'   `data_hora` e `descricao`). O resultado de [acompanhar()] nao serve: a linha
#'   do tempo dele nao traz o codigo do movimento.
#' @param ... Repassado a [datajud_processo()] quando `processo` e' um numero.
#' @return Uma tibble com uma linha por instancia (tribunal e grau), da primeira
#'   para a ultima: tribunal, grau, resultado, codigo e descricao (os do
#'   julgamento escolhido), data (Date), data_hora (POSIXct) e demais_resultados
#'   (texto: "data descricao (codigo)", separados por ponto e virgula).
#' @source Lista de codigos baseada na do pacote Python juscraper
#'   (`tabela_resultados`), conferida na tabela de movimentos do CNJ.
#' @examples
#' movimentos <- data.frame(
#'   codigo = c("26", "220", "239"),
#'   descricao = c("Distribuicao", "Improcedencia", "Nao-Provimento"),
#'   data = as.Date(c("2024-01-10", "2024-06-03", "2025-02-20")),
#'   grau = c("G1", "G1", "G2"),
#'   tribunal = "TJPE"
#' )
#' resultado_julgamento(movimentos)
#' \donttest{
#' resultado_julgamento("1234567-89.2024.8.17.0001")
#' }
#' @export
resultado_julgamento <- function(processo, ...) {
  if (inherits(processo, "rjud_processo")) {
    stop("O resultado de acompanhar() nao traz o codigo do movimento: use o numero do processo ou datajud_processo().",
         call. = FALSE)
  }
  movimentos <- if (is.character(processo) && length(processo) == 1) {
    datajud_processo(processo, ...)$movimentos
  } else if (is.list(processo) && !is.data.frame(processo) && !is.null(processo$movimentos)) {
    processo$movimentos
  } else {
    processo
  }
  if (!is.data.frame(movimentos) || !"codigo" %in% names(movimentos)) {
    stop("`processo` precisa ser um numero, o resultado de datajud_processo() ou uma tabela com a coluna `codigo`.",
         call. = FALSE)
  }
  quantos <- nrow(movimentos)
  if (!quantos) return(.resultados_vazios())

  codigo <- as.character(movimentos$codigo)
  tabela <- data.frame(
    tribunal = if (is.null(movimentos$tribunal)) rep(NA_character_, quantos) else as.character(movimentos$tribunal),
    grau = if (is.null(movimentos$grau)) rep(NA_character_, quantos) else as.character(movimentos$grau),
    codigo = codigo,
    descricao = if (is.null(movimentos$descricao)) rep(NA_character_, quantos) else as.character(movimentos$descricao),
    stringsAsFactors = FALSE
  )
  tabela$data <- if (is.null(movimentos$data)) .data_vazia(quantos) else .como_data(movimentos$data)
  tabela$data_hora <- if (is.null(movimentos$data_hora)) .data_hora_vazia(quantos) else movimentos$data_hora
  sem_descricao <- is.na(tabela$descricao) | !nzchar(trimws(tabela$descricao))
  tabela$descricao[sem_descricao] <- .TPU_MOVIMENTOS$nome[match(codigo[sem_descricao], .TPU_MOVIMENTOS$codigo)]

  # Do mais antigo para o mais novo; os sem data no fim. No mesmo instante, o codigo
  # desempata, para a mesma consulta dar sempre a mesma resposta.
  tabela <- tabela[order(tabela$data, tabela$data_hora, suppressWarnings(as.numeric(tabela$codigo)), na.last = TRUE), ]
  tabela$julgamento <- .categorias_dos_codigos(tabela$codigo)$categoria %in% "Julgamento"
  tabela$resultado <- .resultado_dos_codigos(tabela$codigo)

  instancia <- paste(tabela$tribunal, tabela$grau, sep = "\r")
  linhas <- list()
  for (qual in unique(instancia)) {  # na ordem do primeiro movimento de cada instancia
    da_instancia <- tabela[instancia == qual, ]
    julgamentos <- da_instancia[da_instancia$julgamento, ]
    principal <- which(!(julgamentos$codigo %in% .JULGAMENTOS_SEM_RESULTADO_PROPRIO))[1]
    demais <- setdiff(seq_len(nrow(julgamentos)), principal)
    dia_dos_demais <- ifelse(is.na(julgamentos$data[demais]), "sem data", format(julgamentos$data[demais]))
    texto_dos_demais <- sprintf("%s %s (%s)", dia_dos_demais, julgamentos$descricao[demais], julgamentos$codigo[demais])
    # Sem julgamento que diga o resultado, uma linha de NA nas colunas do julgamento.
    escolhido <- julgamentos[if (is.na(principal)) NA_integer_ else principal, ]
    linhas[[length(linhas) + 1]] <- tibble::tibble(
      tribunal = da_instancia$tribunal[1],
      grau = da_instancia$grau[1],
      resultado = escolhido$resultado,
      codigo = escolhido$codigo,
      descricao = escolhido$descricao,
      data = escolhido$data,
      data_hora = escolhido$data_hora,
      demais_resultados = if (length(demais)) paste(texto_dos_demais, collapse = "; ") else NA_character_
    )
  }
  do.call(rbind, linhas)
}

.resultados_vazios <- function() {
  tibble::tibble(tribunal = character(0), grau = character(0), resultado = character(0), codigo = character(0),
                 descricao = character(0), data = .data_vazia(0), data_hora = .data_hora_vazia(0),
                 demais_resultados = character(0))
}
