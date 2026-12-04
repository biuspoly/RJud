# Fluxo de acompanhamento: descobrir por parte (varrendo o passado), acompanhar
# em lote, baixar as decisoes e monitorar novidades. Tudo por fontes publicas,
# sem autos e sem 2FA.

#' Descobre processos de uma parte pelo DJEN
#'
#' Busca as comunicacoes no nome da parte (razao social), OAB/UF, e devolve a
#' lista de processos distintos encontrados. (O DJEN filtra por nome da parte,
#' nao por CNPJ; use a razao social; pode repetir com grafias diferentes.)
#'
#' O DJEN so' devolve processo que teve COMUNICACAO no periodo. Para achar
#' processo antigo, passe `data_inicio` (data mais velha): a funcao varre o
#' intervalo de `data_fim` ate' `data_inicio` em JANELAS de `janela_dias`,
#' somando o que achar. Sem `data_inicio`, faz uma unica consulta (so' o que o
#' DJEN devolve por padrao).
#'
#' @param nome Razao social da parte.
#' @param oab Numero da OAB do advogado (complemento/alternativa ao nome).
#' @param advogado Nome do advogado. Util quando a parte e' intimada pelo advogado
#'   e nao aparece por nome (e' pelo NOME do advogado, nao pela OAB).
#' @param uf_oab UF da OAB do advogado (vai junto com `oab`). NAO e' o estado do
#'   processo - para isso use `tribunal`.
#' @param tribunal Restringe ao tribunal (sigla do DJEN, ex. `"TJPE"`, `"TRT6"`).
#'   E' o filtro de "estado/justica": sem ele, vem a parte de qualquer tribunal.
#' @param data_inicio Data mais velha a varrer ("YYYY-MM-DD" ou Date). NULL = consulta unica.
#' @param data_fim Data mais nova (padrao hoje).
#' @param janela_dias Tamanho de cada janela de varredura (padrao 30).
#' @param pausa Segundos entre janelas (educado com o servidor).
#' @param progresso Se `TRUE` (padrao), mostra o andamento da varredura (uma
#'   mensagem por janela). So' aparece quando ha' varredura (`data_inicio`).
#' @param ... Repassado a `djen_comunicacoes()` (ex. itens, max_paginas).
#' @return Tibble com `numero`, `tribunal`, `comunicacoes` (quantas apareceram) e
#'   `ultima_data`, um processo por linha.
#' @examples
#' \donttest{
#' buscar_por_parte(nome = "BANCO BRADESCO S A")
#' }
#' @export
buscar_por_parte <- function(nome = NULL, oab = NULL, advogado = NULL, uf_oab = NULL,
                             tribunal = NULL, data_inicio = NULL, data_fim = Sys.Date(),
                             janela_dias = 30, pausa = 0.5, progresso = TRUE, ...) {
  if (is.null(nome) && is.null(oab) && is.null(advogado)) {
    stop("Informe nome (razao social), oab e/ou advogado.")
  }

  comunicacoes_coletadas <- list()
  if (is.null(data_inicio)) {
    comunicacoes_coletadas[[1]] <- djen_comunicacoes(nome = nome, oab = oab, advogado = advogado,
                                                     uf_oab = uf_oab, tribunal = tribunal, ...)
  } else {
    data_fim <- as.Date(data_fim); data_inicio <- as.Date(data_inicio)
    total_janelas <- as.integer(ceiling((as.numeric(data_fim - data_inicio) + 1) / janela_dias))
    termo_busca <- nome %||% advogado %||% oab
    fim_janela <- data_fim; n_janela <- 0L
    while (fim_janela >= data_inicio) {
      inicio_janela <- max(data_inicio, fim_janela - (janela_dias - 1))
      n_janela <- n_janela + 1L
      comunicacoes_janela <- tryCatch(
        djen_comunicacoes(nome = nome, oab = oab, advogado = advogado, uf_oab = uf_oab,
                          tribunal = tribunal,
                          data_inicio = as.character(inicio_janela),
                          data_fim = as.character(fim_janela), ...),
        error = function(e) NULL)
      qtd_comunicacoes <- if (!is.null(comunicacoes_janela)) nrow(comunicacoes_janela) else 0L
      .passo(progresso, n_janela, total_janelas,
             sprintf('"%s" %s..%s: %d comunicacoes', substr(termo_busca, 1, 40),
                     inicio_janela, fim_janela, qtd_comunicacoes))
      if (!is.null(comunicacoes_janela) && nrow(comunicacoes_janela)) {
        comunicacoes_coletadas[[length(comunicacoes_coletadas) + 1]] <- comunicacoes_janela
      }
      fim_janela <- inicio_janela - 1
      if (fim_janela >= data_inicio && pausa > 0) Sys.sleep(pausa)
    }
  }

  comunicacoes_coletadas <- comunicacoes_coletadas[
    vapply(comunicacoes_coletadas, function(tabela) !is.null(tabela) && nrow(tabela) > 0, logical(1))]
  if (!length(comunicacoes_coletadas)) {
    return(tibble::tibble(numero = character(0), tribunal = character(0),
                          comunicacoes = integer(0), ultima_data = character(0)))
  }
  comunicacoes_todas <- do.call(rbind, comunicacoes_coletadas)
  comunicacoes_todas <- comunicacoes_todas[!is.na(comunicacoes_todas$numero) &
                                             nzchar(comunicacoes_todas$numero), ]
  numeros_unicos <- unique(comunicacoes_todas$numero)
  tibble::tibble(
    numero = numeros_unicos,
    tribunal = vapply(numeros_unicos, function(numero) sigla_por_numero(numero) %||% NA_character_, character(1)),
    comunicacoes = vapply(numeros_unicos, function(numero) sum(comunicacoes_todas$numero == numero), integer(1)),
    ultima_data = vapply(numeros_unicos, function(numero) {
      datas_do_processo <- comunicacoes_todas$data[comunicacoes_todas$numero == numero]
      substr(max(datas_do_processo, na.rm = TRUE), 1, 10)
    }, character(1))
  )
}

#' Busca por varios criterios de uma vez (afunila ou junta)
#'
#' Roda `buscar_por_parte()` para cada nome de parte e/ou nome de advogado e
#' combina os numeros. Com `todas = TRUE` (padrao) AFUNILA: so' devolve o processo
#' em que TODOS os criterios apareceram (intersecao) -- serve para desambiguar
#' homonimo (ex.: a empresa + um socio) ou cruzar uma parte com o advogado da outra.
#' Com `todas = FALSE` JUNTA: devolve o processo de QUALQUER um dos criterios
#' (uniao) -- serve para cobrir grafias diferentes.
#'
#' O DJEN busca um criterio por vez; com `todas = TRUE` o cruzamento depende de os
#' criterios terem tido comunicacao na MESMA janela varrida -- para alcancar
#' processo antigo, passe `data_inicio` (repassado a `buscar_por_parte()`).
#'
#' @param nomes Vetor de razoes sociais/partes (buscadas por `nome`).
#' @param advogados Vetor de nomes de advogado (buscados por `advogado`). Junto com
#'   `nomes`, precisa haver pelo menos dois criterios no total.
#' @param tribunal Restringe ao tribunal (ex. `"TJPE"`); repassado a `buscar_por_parte()`.
#' @param todas Se `TRUE` (padrao), so' processos onde TODOS os criterios aparecem
#'   (afunila/intersecao); se `FALSE`, junta os de qualquer um (uniao).
#' @param progresso Se `TRUE` (padrao), mostra o andamento (criterio atual + a
#'   varredura de cada um).
#' @param ... Repassado a `buscar_por_parte()` (`data_inicio`, `janela_dias`, `oab`, `uf_oab`...).
#' @return Tibble no mesmo formato de `buscar_por_parte()` (`comunicacoes` soma as
#'   dos criterios).
#' @examples
#' \donttest{
#' # afunila duas partes: so' onde as duas aparecem
#' buscar_por_partes(c("FOCO ALUGUEL DE CARROS", "NOME DO SOCIO"), tribunal = "TJPE")
#' # parte + advogado: so' onde a parte E o advogado aparecem
#' buscar_por_partes(nomes = "FOCO ALUGUEL DE CARROS", advogados = "NOME DO ADVOGADO")
#' # junta: grafias diferentes da mesma parte
#' buscar_por_partes(c("FOCO ALUGUEL", "FOCO ALUGUEL DE CARROS"), todas = FALSE)
#' }
#' @export
buscar_por_partes <- function(nomes = NULL, advogados = NULL, tribunal = NULL,
                              todas = TRUE, progresso = TRUE, ...) {
  nomes <- unique(nomes[!is.na(nomes) & nzchar(nomes)])
  advogados <- unique(advogados[!is.na(advogados) & nzchar(advogados)])
  total_criterios <- length(nomes) + length(advogados)
  if (total_criterios < 2) stop("Informe pelo menos dois criterios (em nomes e/ou advogados).")
  achados_por_criterio <- vector("list", total_criterios)
  indice <- 0L
  for (nome_parte in nomes) {
    indice <- indice + 1L
    .passo(progresso, indice, total_criterios, sprintf('parte "%s"', substr(nome_parte, 1, 40)))
    achados_por_criterio[[indice]] <- buscar_por_parte(nome = nome_parte, tribunal = tribunal,
                                                       progresso = progresso, ...)
  }
  for (nome_advogado in advogados) {
    indice <- indice + 1L
    .passo(progresso, indice, total_criterios, sprintf('advogado "%s"', substr(nome_advogado, 1, 40)))
    achados_por_criterio[[indice]] <- buscar_por_parte(advogado = nome_advogado, tribunal = tribunal,
                                                       progresso = progresso, ...)
  }
  numeros_por_criterio <- lapply(achados_por_criterio, function(achado) achado$numero)
  numeros_comuns <- if (todas) Reduce(intersect, numeros_por_criterio) else Reduce(union, numeros_por_criterio)
  tabela_vazia <- tibble::tibble(numero = character(0), tribunal = character(0),
                                 comunicacoes = integer(0), ultima_data = character(0))
  if (!length(numeros_comuns)) return(tabela_vazia)
  achados_juntos <- do.call(rbind, achados_por_criterio)
  achados_juntos <- achados_juntos[achados_juntos$numero %in% numeros_comuns, ]
  numeros_unicos <- unique(achados_juntos$numero)
  tibble::tibble(
    numero = numeros_unicos,
    tribunal = unname(vapply(numeros_unicos, function(numero) achados_juntos$tribunal[achados_juntos$numero == numero][1], character(1))),
    comunicacoes = unname(vapply(numeros_unicos, function(numero) sum(achados_juntos$comunicacoes[achados_juntos$numero == numero]), integer(1))),
    ultima_data = unname(vapply(numeros_unicos, function(numero) max(achados_juntos$ultima_data[achados_juntos$numero == numero], na.rm = TRUE), character(1)))
  )
}

#' Acompanha uma lista de processos de uma vez
#'
#' Roda `acompanhar()` para cada numero. Por padrao devolve UMA tabela-resumo
#' (uma linha por processo). Com `detalhado = TRUE`, devolve a lista dos objetos
#' completos (um `rjud_processo` por numero, com `$movimentos` e `$comunicacoes`),
#' como se voce tivesse rodado `acompanhar()` em cada um.
#'
#' @param numeros Vetor de numeros CNJ.
#' @param pausa Segundos entre processos.
#' @param detalhado Se `TRUE`, devolve a lista de objetos completos em vez do
#'   resumo (padrao `FALSE`).
#' @param progresso Se `TRUE` (padrao), mostra qual processo esta' sendo consultado.
#' @param ... Repassado a `acompanhar()`.
#' @return Com `detalhado = FALSE` (padrao): uma tibble-resumo (os objetos
#'   completos tambem ficam em `attr(x, "detalhes")`). Com `detalhado = TRUE`:
#'   uma lista nomeada (por numero) de objetos `rjud_processo`.
#' @examples
#' \donttest{
#' tab  <- acompanhar_lote(c("1234567-89.2024.8.17.0001"))                     # resumo
#' objs <- acompanhar_lote(c("1234567-89.2024.8.17.0001"), detalhado = TRUE)   # objetos
#' objs[[1]]$movimentos
#' }
#' @export
acompanhar_lote <- function(numeros, pausa = 1, detalhado = FALSE, progresso = TRUE, ...) {
  numeros <- unique(numeros)
  processos <- vector("list", length(numeros))
  for (indice in seq_along(numeros)) {
    numero <- numeros[indice]
    .passo(progresso, indice, length(numeros), sprintf("processo %s", .formatar_cnj(numero)))
    processos[[indice]] <- tryCatch(acompanhar(numero, ...),
                    error = function(e) structure(list(numero = .formatar_cnj(numero),
                      dados = tibble::tibble(tribunal = sigla_por_numero(numero) %||% NA_character_),
                      movimentos = tibble::tibble(), comunicacoes = tibble::tibble(),
                      fontes = character(0), erros = list(geral = conditionMessage(e))),
                      class = "rjud_processo"))
    if (indice < length(numeros) && pausa > 0) Sys.sleep(pausa)
  }
  processos <- stats::setNames(processos, numeros)
  if (detalhado) return(processos)

  # resumo: uma linha por processo (o detalhe completo fica no atributo "detalhes")
  linhas_resumo <- lapply(processos, function(processo) {
    ultimo_movimento <- if (!is.null(processo$movimentos) && nrow(processo$movimentos)) processo$movimentos[1, ] else NULL
    tibble::tibble(
      numero = processo$numero,
      tribunal = if ("tribunal" %in% names(processo$dados)) processo$dados$tribunal[1] %||% NA_character_ else NA_character_,
      classe = if ("classe" %in% names(processo$dados)) processo$dados$classe[1] %||% NA_character_ else NA_character_,
      n_movimentos = if (!is.null(processo$movimentos)) nrow(processo$movimentos) else 0L,
      n_comunicacoes = if (!is.null(processo$comunicacoes)) nrow(processo$comunicacoes) else 0L,
      ultimo_mov_data = if (!is.null(ultimo_movimento)) substr(ultimo_movimento$data %||% "", 1, 10) else NA_character_,
      ultimo_mov = if (!is.null(ultimo_movimento)) substr(ultimo_movimento$descricao %||% "", 1, 120) else NA_character_,
      fontes = paste(processo$fontes %||% "-", collapse = ","),
      erro = if (length(processo$erros)) paste(names(processo$erros), collapse = ",") else NA_character_
    )
  })
  tabela_resumo <- tibble::as_tibble(do.call(rbind, linhas_resumo))
  attr(tabela_resumo, "detalhes") <- processos
  tabela_resumo
}

#' Baixa as decisoes publicadas (texto e/ou PDF) de uma lista de processos
#'
#' Para cada processo, pega as comunicacoes do DJEN e grava, numa subpasta com os
#' digitos do numero, o TEXTO (`.txt`, com cabecalho) e/ou o PDF (`.pdf`, pelo
#' link). E' decisao/sentenca/despacho ja publicado - nao e' autos.
#'
#' @param numeros Vetor de numeros CNJ.
#' @param pasta Pasta raiz onde gravar (criada se nao existir).
#' @param pdf,texto Gravar o PDF e/ou o texto (padrao ambos).
#' @param pausa Segundos entre processos.
#' @param progresso Se `TRUE` (padrao), mostra cada processo e quanto gravou.
#' @param ... Repassado a `djen_comunicacoes()`.
#' @return Tibble-resumo: numero, comunicacoes, txt gravados, pdf gravados, pasta.
#' @examples
#' \donttest{
#' baixar_decisoes("1234567-89.2024.8.17.0001", pasta = file.path(tempdir(), "decisoes"))
#' }
#' @export
baixar_decisoes <- function(numeros, pasta, pdf = TRUE, texto = TRUE, pausa = 1,
                            progresso = TRUE, ...) {
  if (!dir.exists(pasta)) dir.create(pasta, recursive = TRUE)
  numeros <- unique(numeros)
  resumo_por_processo <- vector("list", length(numeros))
  for (indice in seq_along(numeros)) {
    numero <- numeros[indice]
    comunicacoes <- tryCatch(djen_comunicacoes(numero = numero, ...), error = function(e) NULL)
    subpasta <- file.path(pasta, .so_digitos(numero))
    qtd_txt <- 0L; qtd_pdf <- 0L
    if (!is.null(comunicacoes) && nrow(comunicacoes)) {
      if (!dir.exists(subpasta)) dir.create(subpasta, recursive = TRUE)
      for (indice_com in seq_len(nrow(comunicacoes))) {
        rotulo <- sprintf("%03d_%s_%s", indice_com, substr(comunicacoes$data[indice_com] %||% "", 1, 10),
                          .nome_arquivo_seguro(comunicacoes$tipo[indice_com] %||% "comunicacao"))
        if (texto && nzchar(comunicacoes$texto[indice_com] %||% "")) {
          cabecalho <- c(paste("Processo:", comunicacoes$numero[indice_com]),
                         paste("Data:", comunicacoes$data[indice_com]),
                         paste("Tribunal:", comunicacoes$tribunal[indice_com]),
                         paste("Tipo:", comunicacoes$tipo[indice_com]),
                         paste("Documento:", comunicacoes$documento[indice_com]),
                         paste("Classe:", comunicacoes$classe[indice_com]),
                         paste("Orgao:", comunicacoes$orgao[indice_com]),
                         paste("Advogados:", comunicacoes$advogados[indice_com]),
                         "", "--------", "", comunicacoes$texto[indice_com])
          conexao <- file(file.path(subpasta, paste0(rotulo, ".txt")), open = "w", encoding = "UTF-8")
          writeLines(enc2utf8(cabecalho), conexao); close(conexao)
          qtd_txt <- qtd_txt + 1L
        }
        if (pdf && nzchar(comunicacoes$hash[indice_com] %||% "")) {
          baixou_pdf <- tryCatch({ djen_baixar_teor(comunicacoes$hash[indice_com],
                                                    file.path(subpasta, paste0(rotulo, ".pdf"))); TRUE },
                                 error = function(e) FALSE)
          if (baixou_pdf) qtd_pdf <- qtd_pdf + 1L
        }
      }
    }
    .passo(progresso, indice, length(numeros),
           sprintf("processo %s: %d txt, %d pdf", .formatar_cnj(numero), qtd_txt, qtd_pdf))
    resumo_por_processo[[indice]] <- tibble::tibble(
      numero = .formatar_cnj(numero),
      comunicacoes = if (is.null(comunicacoes)) 0L else nrow(comunicacoes),
      txt = qtd_txt, pdf = qtd_pdf,
      pasta = if (qtd_txt + qtd_pdf > 0) subpasta else NA_character_
    )
    if (indice < length(numeros) && pausa > 0) Sys.sleep(pausa)
  }
  tibble::as_tibble(do.call(rbind, resumo_por_processo))
}

#' Monitora processos e devolve apenas as NOVIDADES desde a ultima checagem
#'
#' Guarda um "estado" em disco (quais movimentos/comunicacoes ja foram vistos) e,
#' a cada execucao, retorna so o que apareceu de novo. E o acompanhamento de
#' verdade: rode periodicamente (cron/agendador) e aja sobre o que voltar.
#'
#' @param numeros Vetor de numeros CNJ.
#' @param arquivo Caminho do arquivo de estado (.rds).
#' @param progresso Se `TRUE` (padrao), mostra cada processo e quantas novidades achou.
#' @param ... Repassado a `acompanhar()`.
#' @return Tibble de novidades (numero, fonte, data, descricao). Vazio = nada novo.
#' @examples
#' \donttest{
#' monitorar("1234567-89.2024.8.17.0001", arquivo = file.path(tempdir(), "estado.rds"))
#' }
#' @export
monitorar <- function(numeros, arquivo = "rjud_estado.rds", progresso = TRUE, ...) {
  estado <- if (file.exists(arquivo)) readRDS(arquivo) else list()
  numeros <- unique(numeros)
  novidades <- list()
  for (indice in seq_along(numeros)) {
    numero <- numeros[indice]
    digitos <- .so_digitos(numero)
    processo <- tryCatch(acompanhar(numero, ...), error = function(e) NULL)
    if (is.null(processo) || is.null(processo$movimentos) || !nrow(processo$movimentos)) {
      .passo(progresso, indice, length(numeros), sprintf("processo %s: 0 novidades", .formatar_cnj(numero)))
      next
    }
    chaves_atuais <- paste(processo$movimentos$fonte, processo$movimentos$data, processo$movimentos$descricao)
    chaves_vistas <- estado[[digitos]] %||% character(0)
    eh_novo <- !(chaves_atuais %in% chaves_vistas)
    if (any(eh_novo)) {
      movimentos_novos <- processo$movimentos[eh_novo, ]
      movimentos_novos$numero <- processo$numero
      novidades[[digitos]] <- movimentos_novos
    }
    .passo(progresso, indice, length(numeros),
           sprintf("processo %s: %d novidades", .formatar_cnj(numero), sum(eh_novo)))
    estado[[digitos]] <- union(chaves_vistas, chaves_atuais)
  }
  saveRDS(estado, arquivo)
  if (!length(novidades)) {
    message("Nenhuma novidade.")
    return(tibble::tibble())
  }
  tabela_novidades <- tibble::as_tibble(do.call(rbind, novidades))
  tabela_novidades[, c("numero", "fonte", "data", "descricao")]
}
