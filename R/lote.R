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
buscar_por_parte <- function(nome = NULL, oab = NULL, uf_oab = NULL, tribunal = NULL,
                             data_inicio = NULL, data_fim = Sys.Date(), janela_dias = 30,
                             pausa = 0.5, progresso = TRUE, ...) {
  if (is.null(nome) && is.null(oab)) stop("Informe nome (razao social) e/ou oab.")

  coletar <- list()
  if (is.null(data_inicio)) {
    coletar[[1]] <- djen_comunicacoes(nome = nome, oab = oab, uf_oab = uf_oab,
                                      tribunal = tribunal, ...)
  } else {
    data_fim <- as.Date(data_fim); data_inicio <- as.Date(data_inicio)
    total <- as.integer(ceiling((as.numeric(data_fim - data_inicio) + 1) / janela_dias))
    alvo <- nome %||% oab
    fim <- data_fim; idx <- 0L
    while (fim >= data_inicio) {
      ini <- max(data_inicio, fim - (janela_dias - 1))
      idx <- idx + 1L
      com <- tryCatch(djen_comunicacoes(nome = nome, oab = oab, uf_oab = uf_oab,
                                        tribunal = tribunal,
                                        data_inicio = as.character(ini),
                                        data_fim = as.character(fim), ...),
                      error = function(e) NULL)
      k <- if (!is.null(com)) nrow(com) else 0L
      .passo(progresso, idx, total,
             sprintf('"%s" %s..%s: %d comunicacoes', substr(alvo, 1, 40), ini, fim, k))
      if (!is.null(com) && nrow(com)) coletar[[length(coletar) + 1]] <- com
      fim <- ini - 1
      if (fim >= data_inicio && pausa > 0) Sys.sleep(pausa)
    }
  }

  coletar <- coletar[vapply(coletar, function(x) !is.null(x) && nrow(x) > 0, logical(1))]
  if (!length(coletar)) {
    return(tibble::tibble(numero = character(0), tribunal = character(0),
                          comunicacoes = integer(0), ultima_data = character(0)))
  }
  todas <- do.call(rbind, coletar)
  todas <- todas[!is.na(todas$numero) & nzchar(todas$numero), ]
  nums <- unique(todas$numero)
  tibble::tibble(
    numero = nums,
    tribunal = vapply(nums, function(n) sigla_por_numero(n) %||% NA_character_, character(1)),
    comunicacoes = vapply(nums, function(n) sum(todas$numero == n), integer(1)),
    ultima_data = vapply(nums, function(n) {
      d <- todas$data[todas$numero == n]; substr(max(d, na.rm = TRUE), 1, 10)
    }, character(1))
  )
}

#' Busca por varias partes de uma vez (afunila ou junta)
#'
#' Roda `buscar_por_parte()` para cada nome e combina os numeros. Com
#' `todas = TRUE` (padrao) AFUNILA: so' devolve o processo em que TODAS as partes
#' apareceram (intersecao) -- serve para desambiguar homonimo (ex.: a empresa + um
#' socio). Com `todas = FALSE` JUNTA: devolve o processo de QUALQUER uma das partes
#' (uniao) -- serve para cobrir grafias/abreviacoes diferentes da mesma parte.
#'
#' O DJEN busca uma parte por vez; com `todas = TRUE` o cruzamento depende de as
#' partes terem tido comunicacao na MESMA janela varrida -- para alcancar processo
#' antigo, passe `data_inicio` (repassado a `buscar_por_parte()`).
#'
#' @param nomes Vetor de razoes sociais/partes (pelo menos duas).
#' @param tribunal Restringe ao tribunal (ex. `"TJPE"`); repassado a `buscar_por_parte()`.
#' @param todas Se `TRUE` (padrao), so' processos onde TODAS as partes aparecem
#'   (afunila/intersecao); se `FALSE`, junta os de qualquer uma (uniao).
#' @param progresso Se `TRUE` (padrao), mostra o andamento (parte atual + a
#'   varredura de cada uma).
#' @param ... Repassado a `buscar_por_parte()` (`data_inicio`, `janela_dias`, `oab`, `uf_oab`...).
#' @return Tibble no mesmo formato de `buscar_por_parte()` (`comunicacoes` soma as
#'   das partes).
#' @examples
#' \donttest{
#' # afunila: so' onde as duas aparecem
#' buscar_por_partes(c("FOCO ALUGUEL DE CARROS", "NOME DO SOCIO"), tribunal = "TJPE")
#' # junta: grafias diferentes da mesma parte
#' buscar_por_partes(c("FOCO ALUGUEL", "FOCO ALUGUEL DE CARROS"), todas = FALSE)
#' }
#' @export
buscar_por_partes <- function(nomes, tribunal = NULL, todas = TRUE, progresso = TRUE, ...) {
  nomes <- unique(nomes[!is.na(nomes) & nzchar(nomes)])
  if (length(nomes) < 2) stop("Informe pelo menos duas partes.")
  achados <- vector("list", length(nomes))
  for (i in seq_along(nomes)) {
    .passo(progresso, i, length(nomes), sprintf('parte "%s"', substr(nomes[i], 1, 40)))
    achados[[i]] <- buscar_por_parte(nome = nomes[i], tribunal = tribunal,
                                     progresso = progresso, ...)
  }
  numeros <- lapply(achados, function(x) x$numero)
  comuns <- if (todas) Reduce(intersect, numeros) else Reduce(union, numeros)
  vazio <- tibble::tibble(numero = character(0), tribunal = character(0),
                          comunicacoes = integer(0), ultima_data = character(0))
  if (!length(comuns)) return(vazio)
  todos <- do.call(rbind, achados)
  todos <- todos[todos$numero %in% comuns, ]
  nums <- unique(todos$numero)
  tibble::tibble(
    numero = nums,
    tribunal = unname(vapply(nums, function(n) todos$tribunal[todos$numero == n][1], character(1))),
    comunicacoes = unname(vapply(nums, function(n) sum(todos$comunicacoes[todos$numero == n]), integer(1))),
    ultima_data = unname(vapply(nums, function(n) max(todos$ultima_data[todos$numero == n], na.rm = TRUE), character(1)))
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
  detalhes <- vector("list", length(numeros))
  for (i in seq_along(numeros)) {
    n <- numeros[i]
    .passo(progresso, i, length(numeros), sprintf("processo %s", .formatar_cnj(n)))
    detalhes[[i]] <- tryCatch(acompanhar(n, ...),
                    error = function(e) structure(list(numero = .formatar_cnj(n),
                      dados = tibble::tibble(tribunal = sigla_por_numero(n) %||% NA_character_),
                      movimentos = tibble::tibble(), comunicacoes = tibble::tibble(),
                      fontes = character(0), erros = list(geral = conditionMessage(e))),
                      class = "rjud_processo"))
    if (i < length(numeros) && pausa > 0) Sys.sleep(pausa)
  }
  detalhes <- stats::setNames(detalhes, numeros)
  if (detalhado) return(detalhes)

  # resumo: uma linha por processo (o detalhe completo fica no atributo "detalhes")
  linhas <- lapply(detalhes, function(obj) {
    ult <- if (!is.null(obj$movimentos) && nrow(obj$movimentos)) obj$movimentos[1, ] else NULL
    tibble::tibble(
      numero = obj$numero,
      tribunal = if ("tribunal" %in% names(obj$dados)) obj$dados$tribunal[1] %||% NA_character_ else NA_character_,
      classe = if ("classe" %in% names(obj$dados)) obj$dados$classe[1] %||% NA_character_ else NA_character_,
      n_movimentos = if (!is.null(obj$movimentos)) nrow(obj$movimentos) else 0L,
      n_comunicacoes = if (!is.null(obj$comunicacoes)) nrow(obj$comunicacoes) else 0L,
      ultimo_mov_data = if (!is.null(ult)) substr(ult$data %||% "", 1, 10) else NA_character_,
      ultimo_mov = if (!is.null(ult)) substr(ult$descricao %||% "", 1, 120) else NA_character_,
      fontes = paste(obj$fontes %||% "-", collapse = ","),
      erro = if (length(obj$erros)) paste(names(obj$erros), collapse = ",") else NA_character_
    )
  })
  res <- tibble::as_tibble(do.call(rbind, linhas))
  attr(res, "detalhes") <- detalhes
  res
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
  resumo <- vector("list", length(numeros))
  for (i in seq_along(numeros)) {
    n <- numeros[i]
    com <- tryCatch(djen_comunicacoes(numero = n, ...), error = function(e) NULL)
    sub <- file.path(pasta, .so_digitos(n))
    ntxt <- 0L; npdf <- 0L
    if (!is.null(com) && nrow(com)) {
      if (!dir.exists(sub)) dir.create(sub, recursive = TRUE)
      for (j in seq_len(nrow(com))) {
        rotulo <- sprintf("%03d_%s_%s", j, substr(com$data[j] %||% "", 1, 10),
                          .nome_arquivo_seguro(com$tipo[j] %||% "comunicacao"))
        if (texto && nzchar(com$texto[j] %||% "")) {
          cab <- c(paste("Processo:", com$numero[j]),
                   paste("Data:", com$data[j]),
                   paste("Tribunal:", com$tribunal[j]),
                   paste("Tipo:", com$tipo[j]),
                   paste("Documento:", com$documento[j]),
                   paste("Classe:", com$classe[j]),
                   paste("Orgao:", com$orgao[j]),
                   paste("Advogados:", com$advogados[j]),
                   "", "--------", "", com$texto[j])
          con <- file(file.path(sub, paste0(rotulo, ".txt")), open = "w", encoding = "UTF-8")
          writeLines(enc2utf8(cab), con); close(con)
          ntxt <- ntxt + 1L
        }
        if (pdf && nzchar(com$hash[j] %||% "")) {
          ok <- tryCatch({ djen_baixar_teor(com$hash[j], file.path(sub, paste0(rotulo, ".pdf"))); TRUE },
                         error = function(e) FALSE)
          if (ok) npdf <- npdf + 1L
        }
      }
    }
    .passo(progresso, i, length(numeros),
           sprintf("processo %s: %d txt, %d pdf", .formatar_cnj(n), ntxt, npdf))
    resumo[[i]] <- tibble::tibble(
      numero = .formatar_cnj(n),
      comunicacoes = if (is.null(com)) 0L else nrow(com),
      txt = ntxt, pdf = npdf,
      pasta = if (ntxt + npdf > 0) sub else NA_character_
    )
    if (i < length(numeros) && pausa > 0) Sys.sleep(pausa)
  }
  tibble::as_tibble(do.call(rbind, resumo))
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
  for (i in seq_along(numeros)) {
    n <- numeros[i]
    nkey <- .so_digitos(n)
    obj <- tryCatch(acompanhar(n, ...), error = function(e) NULL)
    if (is.null(obj) || is.null(obj$movimentos) || !nrow(obj$movimentos)) {
      .passo(progresso, i, length(numeros), sprintf("processo %s: 0 novidades", .formatar_cnj(n)))
      next
    }
    chaves <- paste(obj$movimentos$fonte, obj$movimentos$data, obj$movimentos$descricao)
    vistos <- estado[[nkey]] %||% character(0)
    novos <- !(chaves %in% vistos)
    if (any(novos)) {
      nv <- obj$movimentos[novos, ]
      nv$numero <- obj$numero
      novidades[[nkey]] <- nv
    }
    .passo(progresso, i, length(numeros),
           sprintf("processo %s: %d novidades", .formatar_cnj(n), sum(novos)))
    estado[[nkey]] <- union(vistos, chaves)
  }
  saveRDS(estado, arquivo)
  if (!length(novidades)) {
    message("Nenhuma novidade.")
    return(tibble::tibble())
  }
  out <- tibble::as_tibble(do.call(rbind, novidades))
  out[, c("numero", "fonte", "data", "descricao")]
}
