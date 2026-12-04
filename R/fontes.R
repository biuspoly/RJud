# As duas fontes publicas, cada uma numa funcao. Nenhuma pede certificado nem
# 2FA, e nenhuma baixa autos. DataJud = movimentos; DJEN = comunicacoes (com o
# TEXTO da decisao e o LINK do PDF).

#' Chave publica da API do DataJud (CNJ)
#'
#' A mesma para todos; divulgada na wiki. Pode mudar - confira a wiki se falhar.
#' @return A chave pública, uma string.
#' @examples
#' datajud_apikey_publica()
#' @export
datajud_apikey_publica <- function() {
  "cDZHYzlZa0JadVREZDJCendQbXY6SkJlTzNjLV9TRENyQk1RdnFKZGRQdw=="
}

#' Chave da API do DataJud em uso (env var > default publico)
#'
#' Resolve na ordem: variavel de ambiente `DATAJUD_APIKEY`, senao a chave
#' publica embutida. Se o CNJ trocar a chave, basta
#' `Sys.setenv(DATAJUD_APIKEY = "nova")` (ou definir no .Renviron) - sem editar
#' o pacote.
#' @return A chave em uso, uma string.
#' @examples
#' datajud_apikey()
#' @export
datajud_apikey <- function() {
  Sys.getenv("DATAJUD_APIKEY", unset = datajud_apikey_publica())
}

# Endpoints sobrescreviveis por variavel de ambiente (se a URL mudar).
.datajud_base_url <- function() {
  Sys.getenv("DATAJUD_BASE_URL", unset = "https://api-publica.datajud.cnj.jus.br")
}
.djen_base_url <- function() {
  Sys.getenv("DJEN_BASE_URL", unset = "https://comunicaapi.pje.jus.br/api/v1/comunicacao")
}

.resp_json_tolerante <- function(resp) {
  txt <- httr2::resp_body_string(resp)
  out <- tryCatch(jsonlite::fromJSON(txt, simplifyVector = FALSE), error = function(e) NULL)
  list(json = out, txt = txt)
}

#' Consulta metadados e movimentos de um processo no DataJud
#'
#' Fonte publica (CNJ). Traz classe, assuntos, orgao julgador e a lista de
#' movimentos. Nao traz autos. Busca por NUMERO do processo. Tem retry com
#' espera crescente, porque a API publica costuma estrangular (HTTP 429).
#'
#' Quando o mesmo numero existe em mais de um grau/instancia, junta os
#' movimentos de todos (cada um com sua coluna `grau`), deduplicados.
#'
#' @param numero Numero CNJ do processo.
#' @param apikey Chave da API (padrao: a publica).
#' @param tentativas Quantas vezes insistir em 429/5xx (padrao 4).
#' @return Lista com `$dados` (1 linha; `grau` lista as instancias encontradas)
#'   e `$movimentos` (tibble: data, codigo, descricao, grau).
#' @examples
#' \donttest{
#' datajud_processo("1234567-89.2024.8.17.0001")
#' }
#' @export
datajud_processo <- function(numero, apikey = datajud_apikey(), tentativas = 4) {
  alias <- .datajud_alias(numero)
  if (is.null(alias)) stop("Nao identifiquei o tribunal pelo numero informado.")
  url <- sprintf("%s/%s/_search", .datajud_base_url(), alias)
  # size alto: o mesmo numero pode ter um documento por grau/instancia.
  corpo <- list(size = 100,
                query = list(match = list(numeroProcesso = .so_digitos(numero))))
  resp <- httr2::request(url) |>
    httr2::req_headers(Authorization = paste("APIKey", apikey)) |>
    httr2::req_body_json(corpo) |>
    httr2::req_retry(max_tries = tentativas,
                     is_transient = function(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504),
                     backoff = function(i) min(2 ^ i, 30)) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_perform()
  if (httr2::resp_status(resp) != 200) {
    stop(sprintf("DataJud HTTP %s: %s", httr2::resp_status(resp),
                 substr(httr2::resp_body_string(resp), 1, 200)))
  }
  js <- .resp_json_tolerante(resp)$json
  hits <- js$hits$hits
  if (is.null(hits) || length(hits) == 0) {
    return(list(dados = tibble::tibble(numero = .formatar_cnj(numero)),
                movimentos = tibble::tibble()))
  }
  # O DataJud pode devolver MAIS DE UM documento para o mesmo numero (um por
  # grau/instancia: 1o grau no TJ, recurso no TR). Pega o cadastro do 1o hit,
  # mas junta os movimentos de TODOS os hits -- senao perde a tramitacao das
  # outras instancias (comum no trabalhista). Cada movimento leva o grau de
  # onde veio, e a lista final e' deduplicada.
  src <- hits[[1]]$`_source`
  graus <- unique(stats::na.omit(vapply(hits,
    function(h) h$`_source`$grau %||% NA_character_, character(1))))
  dados <- tibble::tibble(
    numero = .formatar_cnj(numero),
    tribunal = src$tribunal %||% sigla_por_numero(numero) %||% NA_character_,
    classe = src$classe$nome %||% NA_character_,
    orgao_julgador = src$orgaoJulgador$nome %||% NA_character_,
    grau = if (length(graus)) paste(graus, collapse = ", ") else NA_character_,
    data_ajuizamento = src$dataAjuizamento %||% NA_character_
  )
  por_hit <- list()
  for (h in hits) {
    hs <- h$`_source`
    movs <- hs$movimentos %||% list()
    if (!length(movs)) next
    por_hit[[length(por_hit) + 1]] <- tibble::tibble(
      data = vapply(movs, function(m) m$dataHora %||% NA_character_, character(1)),
      codigo = vapply(movs, function(m) as.character(m$codigo %||% NA), character(1)),
      descricao = vapply(movs, function(m) m$nome %||% NA_character_, character(1)),
      grau = hs$grau %||% NA_character_
    )
  }
  movimentos <- if (length(por_hit)) {
    m <- do.call(rbind, por_hit)
    m <- m[!duplicated(m[, c("data", "codigo", "descricao", "grau")]), ]
    m <- m[order(m$data, decreasing = TRUE), ]
    rownames(m) <- NULL
    tibble::as_tibble(m)
  } else tibble::tibble()
  list(dados = dados, movimentos = movimentos)
}

#' Comunicacoes de um processo/parte no DJEN (Comunica)
#'
#' Fonte publica e nacional. Busca por numero do processo, nome da parte (razao
#' social), OAB. Traz as comunicacoes (intimacoes/citacoes) COM o texto inteiro
#' da decisao e o link do PDF - nao os autos.
#'
#' Colunas devolvidas: data, tribunal, numero, tipo, documento, classe, orgao,
#' advogados, texto (teor), link (PDF), hash (para a certidao) e id.
#'
#' @param numero,nome,oab,tribunal Filtros (use pelo menos um).
#' @param uf_oab UF da OAB do advogado (vai no filtro `ufOab`, junto com `oab`).
#'   NAO e' o estado do processo - para filtrar o tribunal use `tribunal`.
#' @param data_inicio,data_fim "YYYY-MM-DD" (opcional).
#' @param itens,max_paginas Paginacao.
#' @param tentativas Quantas vezes insistir em 429/5xx (padrao 4).
#' @param progresso Se `TRUE`, mostra uma mensagem por pagina (padrao `FALSE` --
#'   util para nome generico que pagina muito; fica quieto dentro da varredura).
#' @return Uma tibble de comunicacoes.
#' @examples
#' \donttest{
#' djen_comunicacoes(nome = "BANCO BRADESCO S A")
#' }
#' @export
djen_comunicacoes <- function(numero = NULL, nome = NULL, oab = NULL, uf_oab = NULL,
                              tribunal = NULL, data_inicio = NULL, data_fim = NULL,
                              itens = 50, max_paginas = 50, tentativas = 4,
                              progresso = FALSE) {
  base <- .djen_base_url()
  coletado <- list()
  pagina <- 1
  repeat {
    if (pagina > max_paginas) break
    q <- list(pagina = pagina, itensPorPagina = itens)
    if (!is.null(numero)) q$numeroProcesso <- .so_digitos(numero)
    if (!is.null(nome)) q$nomeParte <- nome
    if (!is.null(oab)) q$numeroOab <- oab
    if (!is.null(uf_oab)) q$ufOab <- uf_oab
    if (!is.null(tribunal)) q$siglaTribunal <- tribunal
    if (!is.null(data_inicio)) q$dataDisponibilizacaoInicio <- data_inicio
    if (!is.null(data_fim)) q$dataDisponibilizacaoFim <- data_fim
    resp <- httr2::request(base) |>
      httr2::req_url_query(!!!q) |>
      httr2::req_headers(Accept = "application/json") |>
      httr2::req_retry(max_tries = tentativas,
                       is_transient = function(resp) httr2::resp_status(resp) %in% c(429, 500, 502, 503, 504),
                       backoff = function(i) min(2 ^ i, 30)) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform()
    if (httr2::resp_status(resp) != 200) {
      if (pagina == 1) {
        warning(sprintf("DJEN HTTP %s. Confira params em comunica.pje.jus.br.",
                        httr2::resp_status(resp)))
      }
      break
    }
    js <- .resp_json_tolerante(resp)$json
    itens_pg <- js$items %||% js$content %||% js$data %||% list()
    if (!length(itens_pg)) break
    coletado <- c(coletado, itens_pg)
    if (isTRUE(progresso)) {
      message(sprintf("DJEN pagina %d: %d itens (acumulado %d)",
                      pagina, length(itens_pg), length(coletado)))
    }
    if (length(itens_pg) < itens) break
    pagina <- pagina + 1
  }
  if (!length(coletado)) return(tibble::tibble())
  pega <- function(m, ...) {
    for (k in c(...)) if (!is.null(m[[k]])) return(m[[k]])
    NA_character_
  }
  # advogados: a comunicacao traz uma lista de destinatarioadvogados, cada um
  # com o advogado aninhado; junta os nomes numa string so.
  advs <- function(m) {
    lst <- m[["destinatarioadvogados"]]
    if (is.null(lst) || !length(lst)) return(NA_character_)
    nomes <- vapply(lst, function(a) {
      adv <- a[["advogado"]] %||% a
      as.character(adv[["nome"]] %||% NA_character_)
    }, character(1))
    nomes <- nomes[!is.na(nomes) & nzchar(nomes)]
    if (!length(nomes)) NA_character_ else paste(unique(nomes), collapse = "; ")
  }
  tibble::tibble(
    data = vapply(coletado, function(m) as.character(pega(m, "data_disponibilizacao", "dataDisponibilizacao")), character(1)),
    tribunal = vapply(coletado, function(m) as.character(pega(m, "siglaTribunal", "sigla_tribunal")), character(1)),
    numero = vapply(coletado, function(m) .formatar_cnj(as.character(pega(m, "numeroprocessocommascara", "numero_processo", "numeroProcesso"))), character(1)),
    tipo = vapply(coletado, function(m) as.character(pega(m, "tipoComunicacao", "tipo_comunicacao")), character(1)),
    documento = vapply(coletado, function(m) as.character(pega(m, "tipoDocumento")), character(1)),
    classe = vapply(coletado, function(m) as.character(pega(m, "nomeClasse")), character(1)),
    orgao = vapply(coletado, function(m) as.character(pega(m, "nomeOrgao", "nome_orgao")), character(1)),
    advogados = vapply(coletado, advs, character(1)),
    texto = vapply(coletado, function(m) as.character(pega(m, "texto")), character(1)),
    link = vapply(coletado, function(m) as.character(pega(m, "link")), character(1)),
    hash = vapply(coletado, function(m) as.character(pega(m, "hash")), character(1)),
    id = vapply(coletado, function(m) as.character(pega(m, "id")), character(1))
  )
}

#' Baixa a certidao (PDF oficial) de uma comunicacao do DJEN
#'
#' Usa o `hash` da comunicacao no endpoint da certidao (".../HASH/certidao"),
#' que devolve um
#' PDF oficial (certidao da publicacao, com o teor), publico e SEM login. E' o
#' caminho certo para o PDF em off: o campo `link` da comunicacao aponta para o
#' visualizador do PJe (HTML, pede sessao logada) e nao serve aqui.
#'
#' @param hash Hash da comunicacao (coluna `hash` de `djen_comunicacoes()`).
#' @param destino Caminho do arquivo .pdf a gravar.
#' @return O caminho gravado (invisivel).
#' @examples
#' \dontrun{
#' com <- djen_comunicacoes(numero = "1234567-89.2024.8.17.0001")
#' djen_baixar_teor(com$hash[1], file.path(tempdir(), "certidao.pdf"))
#' }
#' @export
djen_baixar_teor <- function(hash, destino) {
  if (is.null(hash) || is.na(hash) || !nzchar(hash)) stop("Comunicacao sem hash.")
  url <- sprintf("%s/%s/certidao", .djen_base_url(), hash)
  httr2::request(url) |>
    httr2::req_retry(max_tries = 4) |>
    httr2::req_perform(path = destino)
  invisible(destino)
}
