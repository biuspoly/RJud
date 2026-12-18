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
#' Janela que falha (o DJEN recusou ou caiu, mesmo depois das novas tentativas)
#' nao vira "0 comunicacoes": sai um aviso com as janelas que faltaram, e elas
#' ficam em `attr(x, "janelas_com_falha")`. Com `pasta`, cada janela completa e'
#' gravada em disco assim que chega; rodar de novo com a mesma `pasta` le as
#' gravadas e busca so' as que faltaram (a varredura longa que cai no meio nao
#' recomeca do zero).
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
#' @param data_fim Data mais nova (padrao hoje). Na retomada, se nao for
#'   informada, vale a gravada na `pasta` (a busca de ontem continua a mesma hoje).
#' @param janela_dias Tamanho de cada janela de varredura (padrao 30).
#' @param pausa Segundos entre janelas (educado com o servidor).
#' @param progresso Se `TRUE` (padrao), mostra o andamento da varredura (uma
#'   mensagem por janela). So' aparece quando ha' varredura (`data_inicio`).
#' @param pasta Pasta onde gravar cada janela, para retomar (padrao `NULL`, sem
#'   gravar). So' vale com `data_inicio`. A pasta guarda os parametros da busca:
#'   usada com outra busca (outro nome, tribunal, periodo...), da' erro em vez de
#'   misturar. Para recomecar do zero, apague a pasta.
#' @param ... Repassado a `djen_comunicacoes()` (ex. itens, max_paginas).
#' @return Tibble com `numero`, `tribunal`, `comunicacoes` (quantas apareceram) e
#'   `ultima_data`, um processo por linha. Com janela que falhou,
#'   `attr(x, "janelas_com_falha")` lista quais.
#' @examples
#' \donttest{
#' buscar_por_parte(nome = "BANCO BRADESCO S A")
#' # varredura longa que pode ser retomada
#' buscar_por_parte(nome = "BANCO BRADESCO S A", tribunal = "TJPE",
#'                  data_inicio = Sys.Date() - 1, janela_dias = 1,
#'                  pasta = file.path(tempdir(), "busca_bradesco"))
#' }
#' @export
buscar_por_parte <- function(nome = NULL, oab = NULL, advogado = NULL, uf_oab = NULL,
                             tribunal = NULL, data_inicio = NULL, data_fim = Sys.Date(),
                             janela_dias = 30, pausa = 0.5, progresso = TRUE,
                             pasta = NULL, ...) {
  if (is.null(nome) && is.null(oab) && is.null(advogado)) {
    stop("Informe nome (razao social), oab e/ou advogado.")
  }
  # missing() deixa de valer depois que data_fim recebe outro valor: guardar antes.
  data_fim_informada <- !missing(data_fim)

  comunicacoes_coletadas <- list()
  janelas_com_falha <- character(0)
  janelas_no_limite <- character(0)
  if (is.null(data_inicio)) {
    if (!is.null(pasta)) warning("`pasta` so' vale com `data_inicio` (varredura); ignorada.")
    comunicacoes_unica <- djen_comunicacoes(nome = nome, oab = oab, advogado = advogado,
                                            uf_oab = uf_oab, tribunal = tribunal, ...)
    if (!is.null(attr(comunicacoes_unica, "falha"))) {
      janelas_com_falha <- sprintf("consulta unica (%s)", attr(comunicacoes_unica, "falha"))
    }
    if (!is.null(attr(comunicacoes_unica, "limite_paginas"))) janelas_no_limite <- "consulta unica"
    comunicacoes_coletadas[[1]] <- comunicacoes_unica
  } else {
    data_inicio <- as.Date(data_inicio)
    data_fim <- as.Date(data_fim)
    if (!is.null(pasta)) {
      extras <- list(...)
      parametros_da_busca <- list(nome = nome, oab = oab, advogado = advogado, uf_oab = uf_oab,
                                  tribunal = tribunal, data_inicio = as.character(data_inicio),
                                  janela_dias = as.numeric(janela_dias),
                                  itens = as.numeric(extras$itens %||% 50),
                                  max_paginas = as.numeric(extras$max_paginas %||% 50))
      data_fim <- .preparar_pasta_da_busca(pasta, parametros_da_busca, data_fim,
                                           data_fim_informada = data_fim_informada)
    }
    total_janelas <- as.integer(ceiling((as.numeric(data_fim - data_inicio) + 1) / janela_dias))
    termo_busca <- nome %||% advogado %||% oab
    fim_janela <- data_fim
    n_janela <- 0L
    while (fim_janela >= data_inicio) {
      inicio_janela <- max(data_inicio, fim_janela - (janela_dias - 1))
      n_janela <- n_janela + 1L
      arquivo_janela <- if (is.null(pasta)) NULL else
        file.path(pasta, sprintf("janela_%s_%s.rds", inicio_janela, fim_janela))
      comunicacoes_gravadas <- .ler_janela_gravada(arquivo_janela)

      if (!is.null(comunicacoes_gravadas)) {
        comunicacoes_janela <- comunicacoes_gravadas
        situacao <- sprintf("%d comunicacoes (ja gravada)", nrow(comunicacoes_janela))
      } else {
        comunicacoes_janela <- tryCatch(
          djen_comunicacoes(nome = nome, oab = oab, advogado = advogado, uf_oab = uf_oab,
                            tribunal = tribunal,
                            data_inicio = as.character(inicio_janela),
                            data_fim = as.character(fim_janela), ...),
          error = function(e) structure(tibble::tibble(), falha = conditionMessage(e)))
        motivo_falha <- attr(comunicacoes_janela, "falha")
        if (is.null(motivo_falha)) {
          .gravar_janela(comunicacoes_janela, arquivo_janela)
          situacao <- sprintf("%d comunicacoes", nrow(comunicacoes_janela))
        } else {
          janelas_com_falha <- c(janelas_com_falha,
                                 sprintf("%s..%s (%s)", inicio_janela, fim_janela, motivo_falha))
          situacao <- sprintf("FALHOU (%s)", motivo_falha)
        }
        if (inicio_janela > data_inicio && pausa > 0) Sys.sleep(pausa)
      }

      if (!is.null(attr(comunicacoes_janela, "limite_paginas"))) {
        janelas_no_limite <- c(janelas_no_limite, sprintf("%s..%s", inicio_janela, fim_janela))
        situacao <- paste(situacao, "-- NO LIMITE de paginas")
      }
      .passo(progresso, n_janela, total_janelas,
             sprintf('"%s" %s..%s: %s', substr(termo_busca, 1, 40),
                     inicio_janela, fim_janela, situacao))
      if (nrow(comunicacoes_janela)) {
        comunicacoes_coletadas[[length(comunicacoes_coletadas) + 1]] <- comunicacoes_janela
      }
      fim_janela <- inicio_janela - 1
    }
  }

  processos <- .resumir_por_processo(comunicacoes_coletadas)
  if (length(janelas_com_falha)) {
    como_completar <- if (is.null(pasta)) {
      "Use `pasta` para poder buscar so' as que faltaram."
    } else {
      "Rode de novo com a mesma `pasta`: so' as que faltaram serao buscadas."
    }
    warning(sprintf("%d janela(s) falharam e o resultado esta' INCOMPLETO: %s. %s",
                    length(janelas_com_falha), paste(janelas_com_falha, collapse = "; "),
                    como_completar), call. = FALSE)
    attr(processos, "janelas_com_falha") <- janelas_com_falha
  }
  if (length(janelas_no_limite)) {
    warning(sprintf(paste0("%d janela(s) pararam no limite de paginas do DJEN e devem ter mais ",
                           "comunicacoes: %s. Use `janela_dias` menor ou `max_paginas` maior ",
                           "(com `pasta`, numa pasta nova)."),
                    length(janelas_no_limite), paste(janelas_no_limite, collapse = "; ")),
            call. = FALSE)
    attr(processos, "janelas_no_limite") <- janelas_no_limite
  }
  processos
}

# Um processo por linha, a partir das comunicacoes de todas as janelas.
.resumir_por_processo <- function(comunicacoes_coletadas) {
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

# Cria a pasta da busca ou confere que ela e' desta mesma busca. Devolve o
# data_fim a usar: o gravado, quando o chamador nao informou outro (senao a
# busca retomada noutro dia ganharia outro "hoje" e outras janelas).
.preparar_pasta_da_busca <- function(pasta, parametros_da_busca, data_fim, data_fim_informada) {
  arquivo_busca <- file.path(pasta, "busca.rds")
  if (!file.exists(arquivo_busca)) {
    if (!dir.exists(pasta)) dir.create(pasta, recursive = TRUE)
    busca_nova <- c(parametros_da_busca, list(data_fim = as.character(data_fim)))
    .gravar_rds_inteiro(busca_nova, arquivo_busca)
    return(data_fim)
  }
  busca_gravada <- readRDS(arquivo_busca)
  nomes_parametros <- names(parametros_da_busca)
  diferentes <- nomes_parametros[!vapply(nomes_parametros, function(nome_parametro) {
    identical(parametros_da_busca[[nome_parametro]], busca_gravada[[nome_parametro]])
  }, logical(1))]
  if (data_fim_informada && !identical(as.character(data_fim), busca_gravada$data_fim)) {
    diferentes <- c(diferentes, "data_fim")
  }
  if (length(diferentes)) {
    stop(sprintf(paste0("A pasta \"%s\" e' de outra busca (difere em: %s). ",
                        "Use outra pasta, ou apague esta para recomecar."),
                 pasta, paste(diferentes, collapse = ", ")), call. = FALSE)
  }
  as.Date(busca_gravada$data_fim)
}

# Le a janela gravada; arquivo ausente ou ilegivel = NULL (a janela e' buscada de novo).
.ler_janela_gravada <- function(arquivo_janela) {
  if (is.null(arquivo_janela) || !file.exists(arquivo_janela)) return(NULL)
  tryCatch(readRDS(arquivo_janela), error = function(e) {
    unlink(arquivo_janela)
    NULL
  })
}

.gravar_janela <- function(comunicacoes_janela, arquivo_janela) {
  if (is.null(arquivo_janela)) return(invisible(NULL))
  .gravar_rds_inteiro(comunicacoes_janela, arquivo_janela)
}

# Grava num temporario e so' depois da' o nome final: queda no meio da gravacao
# nao deixa arquivo cortado com o nome que a retomada le.
.gravar_rds_inteiro <- function(objeto, arquivo) {
  arquivo_temporario <- paste0(arquivo, ".tmp")
  saveRDS(objeto, arquivo_temporario)
  if (!file.rename(arquivo_temporario, arquivo)) {
    unlink(arquivo_temporario)
    stop(sprintf("Nao consegui gravar \"%s\".", arquivo))
  }
  invisible(arquivo)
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
#' @param pasta Pasta para retomar (ver `buscar_por_parte()`); cada criterio grava
#'   na sua subpasta (`parte_<nome>` ou `advogado_<nome>`). Padrao `NULL`, sem gravar.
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
                              todas = TRUE, progresso = TRUE, pasta = NULL, ...) {
  nomes <- unique(nomes[!is.na(nomes) & nzchar(nomes)])
  advogados <- unique(advogados[!is.na(advogados) & nzchar(advogados)])
  total_criterios <- length(nomes) + length(advogados)
  if (total_criterios < 2) stop("Informe pelo menos dois criterios (em nomes e/ou advogados).")
  achados_por_criterio <- vector("list", total_criterios)
  indice <- 0L
  for (nome_parte in nomes) {
    indice <- indice + 1L
    .passo(progresso, indice, total_criterios, sprintf('parte "%s"', substr(nome_parte, 1, 40)))
    pasta_criterio <- if (is.null(pasta)) NULL else
      file.path(pasta, paste0("parte_", .nome_arquivo_seguro(nome_parte)))
    achados_por_criterio[[indice]] <- buscar_por_parte(nome = nome_parte, tribunal = tribunal,
                                                       progresso = progresso,
                                                       pasta = pasta_criterio, ...)
  }
  for (nome_advogado in advogados) {
    indice <- indice + 1L
    .passo(progresso, indice, total_criterios, sprintf('advogado "%s"', substr(nome_advogado, 1, 40)))
    pasta_criterio <- if (is.null(pasta)) NULL else
      file.path(pasta, paste0("advogado_", .nome_arquivo_seguro(nome_advogado)))
    achados_por_criterio[[indice]] <- buscar_por_parte(advogado = nome_advogado, tribunal = tribunal,
                                                       progresso = progresso,
                                                       pasta = pasta_criterio, ...)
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
#'   completos tambem ficam em `attr(x, "detalhes")`), com numero, tribunal,
#'   classe, superior, `transito_em_julgado` e `aguardando_desde` (do
#'   complemento do tribunal, ver [acompanhar()]; `NA` nos outros), quantos
#'   movimentos, comunicacoes e decisoes, o ultimo movimento, as fontes e as que
#'   deram erro. Com `detalhado = TRUE`: uma lista nomeada (por numero) de
#'   objetos `rjud_processo`.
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
                      decisoes = .decisoes_vazias(),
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
      superior = if ("tribunal_superior" %in% names(processo$dados) && !is.na(processo$dados$tribunal_superior[1])) {
        paste(processo$dados$tribunal_superior[1], "-", processo$dados$classe_superior[1] %||% "?")
      } else NA_character_,
      transito_em_julgado = .coluna_dos_dados(processo, "transito_em_julgado"),
      aguardando_desde = .coluna_dos_dados(processo, "aguardando_desde"),
      n_movimentos = if (!is.null(processo$movimentos)) nrow(processo$movimentos) else 0L,
      n_comunicacoes = if (!is.null(processo$comunicacoes)) nrow(processo$comunicacoes) else 0L,
      n_decisoes = if (!is.null(processo$decisoes)) nrow(processo$decisoes) else 0L,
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

# Valor de uma coluna de $dados, ou NA se o processo nao tem a coluna.
.coluna_dos_dados <- function(processo, coluna) {
  if (coluna %in% names(processo$dados)) as.character(processo$dados[[coluna]][1] %||% NA_character_) else NA_character_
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
#' @param ... Repassado a `acompanhar()`. Sem `fontes`, consulta so' o DataJud e
#'   o DJEN: as novidades sao os movimentos, e o complemento do tribunal nao
#'   muda nenhum (nao vale baixar as listas dele a cada rodada).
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
  argumentos <- list(...)
  if (is.null(argumentos$fontes)) argumentos$fontes <- c("datajud", "djen")
  for (indice in seq_along(numeros)) {
    numero <- numeros[indice]
    digitos <- .so_digitos(numero)
    processo <- tryCatch(do.call(acompanhar, c(list(numero), argumentos)), error = function(e) NULL)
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
