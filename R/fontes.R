# As duas fontes publicas, cada uma numa funcao. Nenhuma pede certificado nem
# 2FA, e nenhuma baixa autos. DataJud = movimentos; DJEN = comunicacoes (com o
# TEXTO da decisao e o LINK do PDF).

#' Chave publica da API do DataJud (CNJ)
#'
#' A mesma para todos; divulgada na wiki do CNJ. Quando o CNJ a troca, o RJud
#' le a nova na wiki sozinho (ver [datajud_apikey()]).
#' @return A chave pública, uma string.
#' @examples
#' datajud_apikey_publica()
#' @export
datajud_apikey_publica <- function() {
  "TXpyMllLSUJIOW84aDU4bldtY2M6ZnQxaTN0WkxRcENaanQzWU9aRGw2dw=="
}

#' Chave da API do DataJud em uso
#'
#' Resolve na ordem: variavel de ambiente `DATAJUD_APIKEY`; a chave lida na
#' wiki do CNJ nesta sessao ou guardada numa sessao anterior (ver
#' [datajud_apikey_atualizar()]); a chave publica embutida no pacote.
#'
#' Nao e' preciso fazer nada quando o CNJ troca a chave: se o DataJud recusar
#' a chave em uso, [datajud_processo()] le a vigente na wiki, tenta de novo e,
#' se ela funcionar, guarda para as proximas sessoes.
#' @return A chave em uso, uma string.
#' @examples
#' datajud_apikey()
#' @export
datajud_apikey <- function() {
  chave_do_ambiente <- Sys.getenv("DATAJUD_APIKEY")
  # A da variavel que o DataJud ja' recusou nesta sessao fica de lado.
  if (nzchar(chave_do_ambiente) && !identical(chave_do_ambiente, .rjud_estado$ambiente_recusado)) {
    return(chave_do_ambiente)
  }
  if (!is.null(.rjud_estado$chave)) return(.rjud_estado$chave)
  chave_guardada <- .ler_chave_guardada()
  if (!is.null(chave_guardada)) {
    .rjud_estado$chave <- chave_guardada
    return(chave_guardada)
  }
  datajud_apikey_publica()
}

#' Le na wiki do CNJ a chave vigente do DataJud
#'
#' O CNJ publica a chave publica do DataJud em
#' <https://datajud-wiki.cnj.jus.br/api-publica/acesso/> e a troca de tempos em
#' tempos. Esta funcao le a pagina, confere o formato da chave e passa a usa-la
#' nesta sessao. Com `gravar = TRUE`, guarda tambem na pasta de cache do
#' usuario (`tools::R_user_dir("RJud", "cache")`), para as proximas sessoes.
#'
#' Normalmente nao e' preciso chamar: [datajud_processo()] faz isso sozinho
#' quando o DataJud recusa a chave em uso.
#' @param gravar Guardar a chave na pasta de cache do usuario (padrao `TRUE`).
#' @return A chave lida, invisivel.
#' @examples
#' \donttest{
#' datajud_apikey_atualizar(gravar = FALSE)
#' }
#' @export
datajud_apikey_atualizar <- function(gravar = TRUE) {
  chave <- .chave_da_pagina(.baixar_pagina_da_wiki())
  .rjud_estado$chave <- chave
  .rjud_estado$chave_da_wiki <- chave
  .rjud_estado$wiki_lida_em <- Sys.time()
  if (gravar) .guardar_chave(chave)
  invisible(chave)
}

# Estado da sessao: a chave em uso, a ultima lida na wiki e quando.
.rjud_estado <- new.env(parent = emptyenv())

.datajud_wiki_url <- function() {
  Sys.getenv("DATAJUD_WIKI_URL", unset = "https://datajud-wiki.cnj.jus.br/api-publica/acesso/")
}

.arquivo_da_chave <- function() {
  file.path(tools::R_user_dir("RJud", which = "cache"), "datajud_apikey.txt")
}

# A chave e' base64 de "usuario:segredo"; o que nao tiver esse formato nao e' chave.
.chave_tem_formato <- function(chave) {
  if (!is.character(chave) || length(chave) != 1 || is.na(chave)) return(FALSE)
  if (!grepl("^[A-Za-z0-9+/]{20,}={0,2}$", chave)) return(FALSE)
  decodificada <- tryCatch(rawToChar(jsonlite::base64_dec(chave)), error = function(e) "")
  grepl(":", decodificada, fixed = TRUE)
}

.ler_chave_guardada <- function() {
  arquivo <- .arquivo_da_chave()
  if (!file.exists(arquivo)) return(NULL)
  chave <- tryCatch(trimws(readLines(arquivo, n = 1, warn = FALSE)), error = function(e) "")
  if (length(chave) == 1 && .chave_tem_formato(chave)) chave else NULL
}

.guardar_chave <- function(chave) {
  arquivo <- .arquivo_da_chave()
  gravou <- tryCatch({
    dir.create(dirname(arquivo), recursive = TRUE, showWarnings = FALSE)
    writeLines(chave, arquivo)
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (!gravou) warning("Nao consegui guardar a chave do DataJud em ", arquivo,
                       "; ela vale so' nesta sessao.", call. = FALSE)
  invisible(gravou)
}

.baixar_pagina_da_wiki <- function() {
  resposta <- httr2::request(.datajud_wiki_url()) |>
    httr2::req_user_agent(sprintf("RJud/%s (+https://github.com/biuspoly/RJud)",
                                  utils::packageVersion("RJud"))) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 2) |>
    httr2::req_error(is_error = function(resposta) FALSE) |>
    httr2::req_perform()
  if (httr2::resp_status(resposta) != 200) {
    stop(sprintf("a wiki do CNJ respondeu HTTP %s", httr2::resp_status(resposta)), call. = FALSE)
  }
  httr2::resp_body_string(resposta)
}

# Na pagina a chave vem depois de "APIKey atual", como "Authorization: APIKey <chave>".
# O exemplo "APIKey [Chave Publica]" que vem antes nao passa no formato.
.chave_da_pagina <- function(html) {
  texto <- gsub("<[^>]*>", " ", html)
  texto <- gsub("&quot;", "\"", texto, fixed = TRUE)
  posicao_atual <- regexpr("APIKey atual", texto, ignore.case = TRUE)
  if (posicao_atual > 0) texto <- substring(texto, posicao_atual)
  achados <- regmatches(texto, gregexpr("APIKey\\s+[A-Za-z0-9+/]{20,}={0,2}", texto))[[1]]
  candidatas <- sub("^APIKey\\s+", "", achados)
  candidatas <- candidatas[vapply(candidatas, .chave_tem_formato, logical(1))]
  if (!length(candidatas)) {
    stop("nao achei a chave na pagina da wiki do CNJ (", .datajud_wiki_url(), ")", call. = FALSE)
  }
  candidatas[[1]]
}

# Chamada quando o DataJud recusa `chave_recusada`. Le a wiki no maximo uma vez a
# cada 10 minutos (num lote, os processos seguintes reaproveitam a leitura) e
# devolve a chave de la, ou NULL se nao der ou se for a mesma que foi recusada.
.chave_nova_da_wiki <- function(chave_recusada) {
  lida_em <- .rjud_estado$wiki_lida_em
  leitura_recente <- !is.null(lida_em) &&
    difftime(Sys.time(), lida_em, units = "mins") < 10
  if (!leitura_recente) {
    .rjud_estado$wiki_lida_em <- Sys.time()
    .rjud_estado$chave_da_wiki <- NULL
    .rjud_estado$erro_da_wiki <- NULL
    tryCatch(.rjud_estado$chave_da_wiki <- .chave_da_pagina(.baixar_pagina_da_wiki()),
             error = function(e) .rjud_estado$erro_da_wiki <- conditionMessage(e))
  }
  chave_da_wiki <- .rjud_estado$chave_da_wiki
  if (is.null(chave_da_wiki) || identical(chave_da_wiki, chave_recusada)) return(NULL)
  chave_da_wiki
}

# A chave da wiki funcionou: vale para o resto da sessao e fica guardada. Avisa uma
# vez por sessao (num lote, os outros processos ja' saem com a chave nova).
.passar_a_usar <- function(chave_nova) {
  .rjud_estado$chave <- chave_nova
  .guardar_chave(chave_nova)
  chave_do_ambiente <- Sys.getenv("DATAJUD_APIKEY")
  if (nzchar(chave_do_ambiente)) .rjud_estado$ambiente_recusado <- chave_do_ambiente
  if (isTRUE(.rjud_estado$ja_avisou)) return(invisible())
  .rjud_estado$ja_avisou <- TRUE
  if (nzchar(chave_do_ambiente)) {
    message("RJud: o DataJud recusou a chave da variavel DATAJUD_APIKEY; usei a ",
            "vigente na wiki do CNJ. Apague a variavel (ou o que a define no ",
            ".Renviron) para o RJud seguir a chave sozinho.")
  } else {
    message("RJud: o CNJ trocou a chave do DataJud; a nova foi lida na wiki e guardada.")
  }
  invisible()
}

.datajud_pedir <- function(url, corpo_requisicao, apikey, tentativas) {
  httr2::request(url) |>
    httr2::req_headers(Authorization = paste("APIKey", apikey)) |>
    httr2::req_body_json(corpo_requisicao) |>
    httr2::req_retry(max_tries = tentativas,
                     is_transient = function(resposta) httr2::resp_status(resposta) %in% c(429, 500, 502, 503, 504),
                     backoff = function(tentativa) min(2 ^ tentativa, 30)) |>
    httr2::req_error(is_error = function(resposta) FALSE) |>
    httr2::req_perform()
}

# Endpoints sobrescreviveis por variavel de ambiente (se a URL mudar).
.datajud_base_url <- function() {
  Sys.getenv("DATAJUD_BASE_URL", unset = "https://api-publica.datajud.cnj.jus.br")
}
.djen_base_url <- function() {
  Sys.getenv("DJEN_BASE_URL", unset = "https://comunicaapi.pje.jus.br/api/v1/comunicacao")
}

.resp_json_tolerante <- function(resposta) {
  corpo_texto <- httr2::resp_body_string(resposta)
  json <- tryCatch(jsonlite::fromJSON(corpo_texto, simplifyVector = FALSE), error = function(e) NULL)
  list(json = json, txt = corpo_texto)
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
#' Com `superior = TRUE` (padrao), procura o mesmo numero tambem no tribunal
#' superior que recebe o recurso: STJ (Justica Estadual e Federal), TST
#' (Trabalho) ou TSE (Eleitoral). O numero nao muda quando o processo sobe, entao
#' e' uma consulta a mais, na mesma API. Os movimentos de la' entram com
#' `grau = "SUP"`. Se essa consulta falhar, sai um aviso e o resto continua.
#'
#' O processo da Justica Federal de Minas Gerais de antes de 19/08/2022 tem
#' numero do TRF1 (`4.01.38xx`), mas tramita no TRF6 desde entao, e o DataJud
#' tem um registro em cada tribunal (muitos, so' no TRF6). Para esses numeros, a
#' busca vai aos dois, o TRF6 primeiro, e junta os movimentos; o cadastro e' o
#' do TRF6 quando ele tem o processo. Se um dos dois falhar, sai um aviso e o
#' outro vem.
#'
#' O municipio do orgao julgador vem como codigo do IBGE no DataJud; o nome e a
#' UF saem da API de localidades do IBGE (publica, sem chave), uma consulta por
#' municipio por sessao. Codigo que nao e' de municipio, ou IBGE fora do ar,
#' deixa `municipio` e `uf` em `NA`.
#'
#' Quando o DataJud recusa a chave (HTTP 401) e `apikey` nao foi informada, le
#' a chave vigente na wiki do CNJ, tenta de novo e, se ela funcionar, passa a
#' usa-la e a guarda para as proximas sessoes (ver [datajud_apikey_atualizar()]).
#'
#' @section Datas:
#' `data` e' o dia (Date) e `data_hora`, o dia e a hora (POSIXct), como o
#' tribunal escreveu. O RJud nao converte fuso: o "Z" que o DataJud poe na hora
#' nem sempre e' UTC (na maioria dos tribunais, e' a hora de Brasilia com o
#' rotulo errado), e converter mudaria o dia de movimentos da madrugada. A hora
#' sai no fuso fixo de Brasilia (-03:00).
#'
#' @section Categorias:
#' `ato_de` (Magistrado ou Serventuario) e `categoria` (Decisao, Julgamento,
#' Despacho, Escrivao/Diretor de Secretaria...) vem da tabela de movimentos do
#' CNJ pelo codigo do movimento (ver [tpu_movimentos()]); codigo que nao esta' la'
#' fica com `NA`. Para ver so' os atos do juiz:
#' `subset(x$movimentos, ato_de == "Magistrado")`.
#'
#' @param numero Numero CNJ do processo.
#' @param apikey Chave da API. Sem informar, usa [datajud_apikey()] e se
#'   atualiza sozinha quando o CNJ troca a chave; informada, e' usada como veio.
#' @param tentativas Quantas vezes insistir em 429/5xx (padrao 4).
#' @param superior Procurar tambem o recurso no tribunal superior (padrao `TRUE`).
#' @return Lista com `$dados` e `$movimentos`. `$dados` tem 1 linha: numero,
#'   tribunal, classe, orgao_julgador, grau (as instancias encontradas, ex.
#'   "G1, G2, SUP"), data_ajuizamento (Date), sistema (PJe, SAJ, eproc...),
#'   formato (Eletronico ou Fisico), nivel_sigilo (0 = publico), municipio e uf
#'   do orgao julgador, tribunal_superior e classe_superior (o recurso no
#'   tribunal superior, `NA` se nao houver) e transito_em_julgado (Date: o dia do
#'   ultimo movimento "Transito em julgado", codigo 848 da tabela do CNJ, em
#'   qualquer instancia; `NA` se nao houver). `$movimentos` e' uma tibble com
#'   data, data_hora, codigo, descricao, ato_de, categoria, grau e tribunal, do
#'   mais recente para o mais antigo.
#' @examples
#' \donttest{
#' processo <- datajud_processo("1234567-89.2024.8.17.0001")
#' subset(processo$movimentos, ato_de == "Magistrado")
#' }
#' @export
datajud_processo <- function(numero, apikey = datajud_apikey(), tentativas = 4, superior = TRUE) {
  chave_automatica <- missing(apikey)
  aliases_de_origem <- .datajud_aliases(numero)
  if (!length(aliases_de_origem)) stop("Nao identifiquei o tribunal pelo numero informado.")

  # Na Justica Federal de Minas sao dois indices (TRF6 e TRF1); nos outros, um.
  ocorrencias <- list()
  falhas <- list()
  chave_em_uso <- apikey
  for (alias_datajud in aliases_de_origem) {
    busca <- tryCatch(.datajud_buscar(alias_datajud, numero, chave_em_uso, chave_automatica, tentativas),
                      error = function(e) e)
    if (inherits(busca, "error")) {
      falhas[[alias_datajud]] <- busca
      next
    }
    chave_em_uso <- busca$apikey
    ocorrencias <- c(ocorrencias, busca$ocorrencias)
  }
  if (length(falhas) == length(aliases_de_origem)) stop(falhas[[1]])
  for (alias_datajud in names(falhas)) {
    warning(sprintf("Nao consegui consultar o %s (%s); os movimentos de la' podem faltar.",
                    toupper(sub("api_publica_", "", alias_datajud)), conditionMessage(falhas[[alias_datajud]])),
            call. = FALSE)
  }

  alias_superior <- if (isTRUE(superior)) .datajud_alias_superior(numero) else NULL
  ocorrencias_superior <- list()
  if (!is.null(alias_superior)) {
    ocorrencias_superior <- tryCatch(
      .datajud_buscar(alias_superior, numero, chave_em_uso, chave_automatica, tentativas)$ocorrencias,
      error = function(e) {
        warning(sprintf("Nao consegui consultar o %s (%s); os movimentos do recurso podem faltar.",
                        toupper(sub("api_publica_", "", alias_superior)), conditionMessage(e)),
                call. = FALSE)
        list()
      })
  }

  todas_as_ocorrencias <- c(ocorrencias, ocorrencias_superior)
  if (!length(todas_as_ocorrencias)) {
    return(list(dados = tibble::tibble(numero = .formatar_cnj(numero)),
                movimentos = .movimentos_vazios()))
  }
  # O DataJud pode devolver MAIS DE UM documento para o mesmo numero (um por
  # grau/instancia: 1o grau no TJ, recurso no TR). Pega o cadastro do 1o do
  # tribunal de origem, mas junta os movimentos de TODOS -- senao perde a
  # tramitacao das outras instancias (comum no trabalhista). Cada movimento leva
  # o grau de onde veio, e a lista final e' deduplicada.
  cadastro <- todas_as_ocorrencias[[1]]$`_source`
  graus <- unique(stats::na.omit(vapply(todas_as_ocorrencias,
    function(ocorrencia) ocorrencia$`_source`$grau %||% NA_character_, character(1))))
  recurso <- if (length(ocorrencias_superior)) ocorrencias_superior[[1]]$`_source` else NULL
  # Nome diferente da coluna: dentro de tibble(), "municipio" ja' seria a coluna criada.
  lugar_do_orgao <- .municipio_ibge(.primeiro_codigo_ibge(ocorrencias))
  movimentos <- .movimentos_das_ocorrencias(todas_as_ocorrencias)
  dados <- tibble::tibble(
    numero = .formatar_cnj(numero),
    tribunal = cadastro$tribunal %||% sigla_por_numero(numero) %||% NA_character_,
    classe = cadastro$classe$nome %||% NA_character_,
    orgao_julgador = cadastro$orgaoJulgador$nome %||% NA_character_,
    grau = if (length(graus)) paste(graus, collapse = ", ") else NA_character_,
    data_ajuizamento = .ler_datas(cadastro$dataAjuizamento %||% NA_character_)$data,
    sistema = .nome_da_tabela(cadastro$sistema),
    formato = .nome_da_tabela(cadastro$formato),
    nivel_sigilo = as.integer(cadastro$nivelSigilo %||% NA_integer_),
    municipio = lugar_do_orgao$nome,
    uf = lugar_do_orgao$uf,
    tribunal_superior = recurso$tribunal %||% NA_character_,
    classe_superior = recurso$classe$nome %||% NA_character_,
    transito_em_julgado = .dia_do_ultimo(movimentos, .CODIGO_TRANSITO_EM_JULGADO)
  )
  list(dados = dados, movimentos = movimentos)
}

# Os movimentos de todas as ocorrencias numa tibble so', sem repetidos, do mais
# recente para o mais antigo. O mesmo movimento em dois indices (o processo de
# Minas no TRF1 e no TRF6) fica uma vez, com o tribunal do primeiro.
.movimentos_das_ocorrencias <- function(ocorrencias) {
  movimentos_por_ocorrencia <- list()
  for (ocorrencia in ocorrencias) {
    dados_ocorrencia <- ocorrencia$`_source`
    movimentos_brutos <- dados_ocorrencia$movimentos %||% list()
    if (!length(movimentos_brutos)) next
    movimentos_por_ocorrencia[[length(movimentos_por_ocorrencia) + 1]] <- tibble::tibble(
      data_como_veio = vapply(movimentos_brutos, function(movimento) as.character(movimento$dataHora %||% NA_character_), character(1)),
      codigo = vapply(movimentos_brutos, function(movimento) as.character(movimento$codigo %||% NA), character(1)),
      descricao = vapply(movimentos_brutos, function(movimento) movimento$nome %||% NA_character_, character(1)),
      grau = dados_ocorrencia$grau %||% NA_character_,
      tribunal = dados_ocorrencia$tribunal %||% NA_character_
    )
  }
  if (!length(movimentos_por_ocorrencia)) return(.movimentos_vazios())
  juntos <- do.call(rbind, movimentos_por_ocorrencia)
  juntos <- juntos[!duplicated(juntos[, c("data_como_veio", "codigo", "descricao", "grau")]), ]
  datas <- .ler_datas(juntos$data_como_veio)
  categorias <- .categorias_dos_codigos(juntos$codigo)
  movimentos <- tibble::tibble(
    data = datas$data,
    data_hora = datas$data_hora,
    codigo = juntos$codigo,
    descricao = juntos$descricao,
    ato_de = categorias$ato_de,
    categoria = categorias$categoria,
    grau = juntos$grau,
    tribunal = juntos$tribunal
  )
  movimentos[order(movimentos$data, movimentos$data_hora, decreasing = TRUE, na.last = TRUE), ]
}

# Sem movimento, as mesmas colunas: o filtro por ato_de ou categoria funciona igual.
.movimentos_vazios <- function() {
  tibble::tibble(data = .data_vazia(0), data_hora = .data_hora_vazia(0), codigo = character(0),
                 descricao = character(0), ato_de = character(0), categoria = character(0),
                 grau = character(0), tribunal = character(0))
}

# O dia do movimento mais recente com o codigo, ou NA.
.dia_do_ultimo <- function(movimentos, codigo) {
  if (!nrow(movimentos)) return(.data_vazia())
  dias <- movimentos$data[!is.na(movimentos$codigo) & movimentos$codigo == codigo & !is.na(movimentos$data)]
  if (!length(dias)) .data_vazia() else max(dias)
}

# Uma busca pelo numero num indice do DataJud (o do tribunal ou o do superior).
# Devolve as ocorrencias e a chave que funcionou (a da wiki, se a outra foi recusada).
.datajud_buscar <- function(alias_datajud, numero, apikey, chave_automatica, tentativas) {
  url <- sprintf("%s/%s/_search", .datajud_base_url(), alias_datajud)
  # size alto: o mesmo numero pode ter um documento por grau/instancia.
  corpo_requisicao <- list(size = 100,
                           query = list(match = list(numeroProcesso = .so_digitos(numero))))
  resposta <- .datajud_pedir(url, corpo_requisicao, apikey, tentativas)
  if (httr2::resp_status(resposta) == 401 && chave_automatica) {
    chave_nova <- .chave_nova_da_wiki(apikey)
    if (!is.null(chave_nova)) {
      resposta <- .datajud_pedir(url, corpo_requisicao, chave_nova, tentativas)
      if (httr2::resp_status(resposta) != 401) {
        .passar_a_usar(chave_nova)
        apikey <- chave_nova
      }
    }
  }
  if (httr2::resp_status(resposta) == 401) {
    motivo_da_wiki <- if (!chave_automatica) {
      "A chave foi informada em `apikey`, entao nao procurei outra. "
    } else if (!is.null(.rjud_estado$erro_da_wiki)) {
      sprintf("Tentei ler a chave nova na wiki e nao deu (%s). ", .rjud_estado$erro_da_wiki)
    } else {
      "A chave da wiki tambem foi recusada. "
    }
    stop(paste0("DataJud HTTP 401: a chave foi recusada (o CNJ troca a chave publica de ",
                "tempos em tempos). ", motivo_da_wiki, "A vigente fica em ",
                .datajud_wiki_url(), " ; use-a com ",
                "Sys.setenv(DATAJUD_APIKEY = \"...\") ou atualize o RJud."), call. = FALSE)
  }
  if (httr2::resp_status(resposta) != 200) {
    stop(sprintf("DataJud HTTP %s: %s", httr2::resp_status(resposta),
                 substr(httr2::resp_body_string(resposta), 1, 200)))
  }
  json <- .resp_json_tolerante(resposta)$json
  list(ocorrencias = json$hits$hits %||% list(), apikey = apikey)
}

# Nome de um campo de tabela do DataJud (sistema, formato). Os superiores mandam
# codigo -1, "Invalido", quando nao informam: vira NA.
.nome_da_tabela <- function(campo) {
  nome <- campo$nome %||% NA_character_
  codigo <- campo$codigo %||% NA
  if (is.na(nome) || (!is.na(codigo) && codigo < 0)) NA_character_ else as.character(nome)
}

# O primeiro codigo de municipio valido entre os orgaos julgadores. Codigo do IBGE
# tem 7 digitos; o DataJud as vezes manda outro numero (ex. 743), que fica de fora.
.primeiro_codigo_ibge <- function(ocorrencias) {
  for (ocorrencia in ocorrencias) {
    codigo <- ocorrencia$`_source`$orgaoJulgador$codigoMunicipioIBGE %||% NA
    if (!is.na(codigo) && grepl("^[0-9]{7}$", format(codigo, scientific = FALSE))) {
      return(format(codigo, scientific = FALSE))
    }
  }
  NA_character_
}

.ibge_base_url <- function() {
  Sys.getenv("IBGE_MUNICIPIOS_URL", unset = "https://servicodados.ibge.gov.br/api/v1/localidades/municipios")
}

# Nome e UF do municipio pelo codigo do IBGE. Uma consulta por municipio por
# sessao; erro de rede nao fica guardado (tenta de novo no proximo processo).
.municipio_ibge <- function(codigo) {
  sem_municipio <- list(nome = NA_character_, uf = NA_character_)
  if (is.na(codigo)) return(sem_municipio)
  guardados <- .rjud_estado$municipios %||% list()
  if (!is.null(guardados[[codigo]])) return(guardados[[codigo]])
  municipio <- tryCatch(.baixar_municipio_ibge(codigo), error = function(e) NULL)
  if (is.null(municipio)) return(sem_municipio)
  guardados[[codigo]] <- municipio
  .rjud_estado$municipios <- guardados
  municipio
}

.baixar_municipio_ibge <- function(codigo) {
  resposta <- httr2::request(sprintf("%s/%s", .ibge_base_url(), codigo)) |>
    httr2::req_user_agent(sprintf("RJud/%s (+https://github.com/biuspoly/RJud)",
                                  utils::packageVersion("RJud"))) |>
    httr2::req_timeout(15) |>
    httr2::req_retry(max_tries = 2) |>
    httr2::req_error(is_error = function(resposta) FALSE) |>
    httr2::req_perform()
  if (httr2::resp_status(resposta) != 200) {
    stop(sprintf("o IBGE respondeu HTTP %s", httr2::resp_status(resposta)), call. = FALSE)
  }
  json <- .resp_json_tolerante(resposta)$json
  # Codigo que nao existe volta como lista vazia.
  if (is.null(json$nome)) return(list(nome = NA_character_, uf = NA_character_))
  uf <- json$microrregiao$mesorregiao$UF$sigla %||%
    json$`regiao-imediata`$`regiao-intermediaria`$UF$sigla %||% NA_character_
  list(nome = as.character(json$nome), uf = as.character(uf))
}

#' Classifica o tipo de ato de uma comunicacao (sentenca, despacho, decisao...)
#'
#' Heuristica, nao um rotulo limpo da API: o DJEN nao diz "isto e' uma sentenca".
#' Olha primeiro o campo `documento` (o rotulo que o proprio tribunal deu, mais
#' confiavel) e, so' onde ele for generico ("Intimacao (Outros)"), cai pro teor.
#' A primeira regra que casar vence, da mais forte pra mais fraca -- entao num
#' texto que cite "sentenca" e "despacho", vale Sentenca. Devolve um destes:
#' "Acordao", "Sentenca", "Decisao", "Despacho", "Edital" ou "Outros".
#' Acerta a maioria; nao e' 100% (um texto pode citar "sentenca" sem ser a
#' sentenca).
#'
#' @param documento Vetor do campo `documento` (tipoDocumento) do DJEN.
#' @param texto Vetor do teor (`texto`) da comunicacao.
#' @return Vetor de rotulos, do mesmo tamanho da entrada.
#' @examples
#' classificar_decisao("Despacho_Intimacao_Intimacao (Outros)", "Vistos. Defiro...")
#' @export
classificar_decisao <- function(documento, texto) {
  doc <- ifelse(is.na(documento), "", documento)
  txt <- ifelse(is.na(texto), "", texto)
  # Acentos como escape Unicode: o CRAN exige codigo R so' em ASCII.
  rotulos <- c("Ac\u00f3rd\u00e3o", "Senten\u00e7a", "Decis\u00e3o", "Despacho", "Edital")
  padroes <- c("ac[o\u00f3]rd[a\u00e3]o|ementa[: ]",
               "senten[c\u00e7]a|julgo procedente|julgo improcedente|homologo",
               "decis[a\u00e3]o|defiro|indefiro|concedo|tutela|liminar",
               "despacho",
               "edital")
  resultado <- rep("Outros", length(txt))
  ja_classificado <- rep(FALSE, length(txt))
  # 1a passada pelo `documento`; 2a pelo teor, so' onde o documento nao resolveu.
  for (fonte in list(doc, txt)) {
    for (i in seq_along(rotulos)) {
      casa <- !ja_classificado & grepl(padroes[i], fonte, ignore.case = TRUE)
      resultado[casa] <- rotulos[i]
      ja_classificado[casa] <- TRUE
    }
  }
  resultado
}

#' Comunicacoes de um processo/parte no DJEN (Comunica)
#'
#' Fonte publica e nacional. Busca por numero do processo, nome da parte (razao
#' social), OAB. Traz as comunicacoes (intimacoes/citacoes) COM o texto inteiro
#' da decisao e o link do PDF - nao os autos.
#'
#' Colunas devolvidas: data (Date), tribunal, numero, tipo, documento, decisao
#' (classificacao heuristica do ato, ver `classificar_decisao`), classe, orgao,
#' advogados (nome + OAB, ex. "FULANO (OAB SP 405141)"), texto (teor), link (PDF),
#' hash (para a certidao), id e copias.
#'
#' @section O mesmo ato em mais de uma linha:
#' O DJEN publica uma comunicacao por destinatario: o mesmo ato (mesmo
#' processo, dia e texto) pode vir em varias linhas, cada uma com seu `id` e
#' seu `hash`. Em 29/12/2026, num dia de comunicacoes de um banco, 7 atos
#' vieram em 18 linhas. Com `juntar_mesmo_ato = TRUE` (padrao), essas linhas
#' viram uma: ficam o `id`, o `hash` e o `link` da primeira, os `advogados` de
#' todas, e `copias` diz quantas linhas o DJEN tinha. Linha sem texto nunca e'
#' juntada. Com `FALSE`, vem uma linha por comunicacao, como o DJEN publica
#' (`copias` = 1).
#'
#' @section Texto:
#' O `texto` vem limpo: o HTML que alguns tribunais mandam (tabelas, negrito)
#' vira texto corrido, com as quebras de linha no lugar dos paragrafos, e o
#' link vira o texto dele com o endereco entre parenteses; as entidades
#' (`&atilde;`) viram os caracteres; e saem os caracteres invisiveis (hifen
#' oculto, marcas de direcao, espaco de largura zero), os de controle e o espaco
#' das pontas. Em 29/12/2026, em 14.762 comunicacoes de 55 tribunais, nao sobrou
#' tag, entidade nem caractere invisivel.
#'
#' @param numero,nome,oab,tribunal Filtros (use pelo menos um).
#' @param advogado Nome do advogado (filtro `nomeAdvogado`). Util quando a parte
#'   e' intimada pelo advogado e nao aparece por nome; aqui e' pelo NOME, nao OAB.
#' @param uf_oab UF da OAB do advogado (vai no filtro `ufOab`, junto com `oab`).
#'   NAO e' o estado do processo - para filtrar o tribunal use `tribunal`.
#' @param data_inicio,data_fim "YYYY-MM-DD" (opcional).
#' @param itens Comunicacoes por pagina, de 5 a 1000 (padrao 1000, o maximo que
#'   o DJEN atende: em 29/12/2026, 1000 por pagina vieram em menos de um segundo,
#'   e 2000 deram erro). Pagina maior, menos pedidos ao DJEN, que limita o numero
#'   de pedidos (cabecalho `X-RateLimit-Limit: 20`).
#' @param max_paginas Limite de paginas por consulta (padrao 50).
#' @param tentativas Quantas vezes insistir em 429/5xx (padrao 4).
#' @param progresso Se `TRUE`, mostra uma mensagem por pagina (padrao `FALSE` --
#'   util para nome generico que pagina muito; fica quieto dentro da varredura).
#' @param juntar_mesmo_ato Juntar numa linha o mesmo ato publicado para varios
#'   destinatarios (padrao `TRUE`; ver acima).
#' @return Uma tibble de comunicacoes. Se o DJEN recusou alguma pagina (HTTP
#'   diferente de 200, depois das novas tentativas), a tibble traz so' o que veio
#'   antes e o atributo `attr(x, "falha")` diz onde parou; sem falha, o atributo
#'   nao existe. Se parou em `max_paginas` com a ultima pagina cheia (pode haver
#'   mais), `attr(x, "limite_paginas")` traz o limite. A busca para na primeira
#'   pagina incompleta: o total que o DJEN informa nao e' confiavel (para em 10
#'   mil e, na busca sem termo, so' com tribunal e data, vem igual ao numero de
#'   itens da pagina).
#' @section Mais de 10 mil comunicacoes:
#' O DJEN conta ate' 10 mil e nao entrega muito alem disso numa consulta: em
#' 29/12/2026, um dia com 10.981 comunicacoes veio inteiro, e uma semana do
#' mesmo banco deu erro na pagina 11. Quando isso acontece, `attr(x, "falha")`
#' diz que o limite foi alcancado; divida o periodo (ou use [buscar_por_parte()],
#' que consulta por janelas) ou filtre o tribunal.
#' @examples
#' \donttest{
#' ontem <- format(Sys.Date() - 1)
#' djen_comunicacoes(nome = "BANCO BRADESCO S A", data_inicio = ontem, data_fim = ontem)
#' }
#' @export
djen_comunicacoes <- function(numero = NULL, nome = NULL, oab = NULL, uf_oab = NULL,
                              advogado = NULL, tribunal = NULL, data_inicio = NULL,
                              data_fim = NULL, itens = 1000, max_paginas = 50,
                              tentativas = 4, progresso = FALSE, juntar_mesmo_ato = TRUE) {
  # Abaixo de 5 o DJEN serve 5 assim mesmo, e a contagem das paginas sairia errada.
  if (!is.numeric(itens) || length(itens) != 1 || is.na(itens) ||
      itens < 5 || itens > .DJEN_MAXIMO_POR_PAGINA) {
    stop(sprintf("`itens` vai de 5 a %d: o DJEN nao atende paginas maiores.", .DJEN_MAXIMO_POR_PAGINA),
         call. = FALSE)
  }
  url_base <- .djen_base_url()
  itens_coletados <- list()
  falha <- NULL
  parou_no_limite <- FALSE
  pagina <- 1
  repeat {
    if (pagina > max_paginas) {
      parou_no_limite <- TRUE
      break
    }
    parametros <- list(pagina = pagina, itensPorPagina = itens)
    if (!is.null(numero)) parametros$numeroProcesso <- .so_digitos(numero)
    if (!is.null(nome)) parametros$nomeParte <- nome
    if (!is.null(oab)) parametros$numeroOab <- oab
    if (!is.null(uf_oab)) parametros$ufOab <- uf_oab
    if (!is.null(advogado)) parametros$nomeAdvogado <- advogado
    if (!is.null(tribunal)) parametros$siglaTribunal <- tribunal
    if (!is.null(data_inicio)) parametros$dataDisponibilizacaoInicio <- data_inicio
    if (!is.null(data_fim)) parametros$dataDisponibilizacaoFim <- data_fim
    resposta <- httr2::request(url_base) |>
      httr2::req_url_query(!!!parametros) |>
      httr2::req_headers(Accept = "application/json") |>
      httr2::req_retry(max_tries = tentativas,
                       is_transient = function(resposta) httr2::resp_status(resposta) %in% c(429, 500, 502, 503, 504),
                       backoff = function(tentativa) min(2 ^ tentativa, 30)) |>
      httr2::req_error(is_error = function(resposta) FALSE) |>
      httr2::req_perform()
    if (httr2::resp_status(resposta) != 200) {
      if (pagina == 1) {
        warning(sprintf("DJEN HTTP %s. Confira params em comunica.pje.jus.br.",
                        httr2::resp_status(resposta)))
      }
      falha <- sprintf("DJEN HTTP %s na pagina %d", httr2::resp_status(resposta), pagina)
      if (length(itens_coletados) >= .DJEN_TETO_DA_CONTAGEM) {
        falha <- sprintf("%s, depois de %d comunicacoes: o DJEN nao entrega muito mais que %d por consulta; divida o periodo ou filtre o tribunal",
                         falha, length(itens_coletados), .DJEN_TETO_DA_CONTAGEM)
      }
      break
    }
    json <- .resp_json_tolerante(resposta)$json
    itens_da_pagina <- json$items %||% json$content %||% json$data %||% list()
    if (!length(itens_da_pagina)) break
    itens_coletados <- c(itens_coletados, itens_da_pagina)
    # O "count" do DJEN nao serve para parar: para em 10 mil (10000 = "10 mil ou mais";
    # em 29/12/2026, um dia com count 10000 trouxe 10981) e, na busca sem termo (so'
    # tribunal e data), vem com o numero de itens da propria pagina (30/12/2026). Fica so'
    # na mensagem de progresso, quando promete mais do que a pagina trouxe.
    if (isTRUE(progresso)) {
      total_no_djen <- suppressWarnings(as.numeric(json$count %||% NA_real_))
      total_valido <- !is.na(total_no_djen) && total_no_djen > length(itens_da_pagina) &&
        total_no_djen < .DJEN_TETO_DA_CONTAGEM
      message(sprintf("DJEN pagina %d: %d itens (acumulado %d%s)",
                      pagina, length(itens_da_pagina), length(itens_coletados),
                      if (total_valido) sprintf(" de %d", as.integer(total_no_djen)) else ""))
    }
    if (length(itens_da_pagina) < itens) break
    pagina <- pagina + 1
  }
  if (!length(itens_coletados)) {
    tabela_vazia <- tibble::tibble()
    attr(tabela_vazia, "falha") <- falha
    return(tabela_vazia)
  }
  # O primeiro campo que veio preenchido (null e objeto vazio contam como ausentes).
  primeiro_valor <- function(item, ...) {
    for (chave in c(...)) if (length(item[[chave]])) return(item[[chave]])
    NA_character_
  }
  # advogados: a comunicacao traz uma lista de destinatarioadvogados, cada um com
  # o advogado aninhado (nome + numero_oab + uf_oab). Junta "NOME (OAB UF NUMERO)"
  # numa string so' -- a OAB vem do proprio DJEN, nao precisa de outra consulta.
  juntar_advogados <- function(item) {
    lista_advogados <- item[["destinatarioadvogados"]]
    if (is.null(lista_advogados) || !length(lista_advogados)) return(NA_character_)
    rotulos <- vapply(lista_advogados, function(destinatario) {
      advogado <- destinatario[["advogado"]] %||% destinatario
      nome <- as.character(advogado[["nome"]] %||% NA_character_)
      if (is.na(nome) || !nzchar(nome)) return(NA_character_)
      numero_oab <- as.character(advogado[["numero_oab"]] %||% "")
      uf_oab <- as.character(advogado[["uf_oab"]] %||% "")
      if (nzchar(numero_oab)) sprintf("%s (OAB %s %s)", nome, uf_oab, numero_oab) else nome
    }, character(1))
    rotulos <- rotulos[!is.na(rotulos) & nzchar(rotulos)]
    if (!length(rotulos)) NA_character_ else paste(unique(rotulos), collapse = "; ")
  }
  tabela <- tibble::tibble(
    data = .ler_datas(vapply(itens_coletados, function(item) as.character(primeiro_valor(item, "data_disponibilizacao", "dataDisponibilizacao", "datadisponibilizacao")), character(1)))$data,
    tribunal = vapply(itens_coletados, function(item) as.character(primeiro_valor(item, "siglaTribunal", "sigla_tribunal")), character(1)),
    numero = vapply(itens_coletados, function(item) .formatar_cnj(as.character(primeiro_valor(item, "numeroprocessocommascara", "numero_processo", "numeroProcesso"))), character(1)),
    tipo = .sem_invisiveis(vapply(itens_coletados, function(item) as.character(primeiro_valor(item, "tipoComunicacao", "tipo_comunicacao")), character(1))),
    documento = .sem_invisiveis(vapply(itens_coletados, function(item) as.character(primeiro_valor(item, "tipoDocumento")), character(1))),
    classe = .sem_invisiveis(vapply(itens_coletados, function(item) as.character(primeiro_valor(item, "nomeClasse")), character(1))),
    orgao = .sem_invisiveis(vapply(itens_coletados, function(item) as.character(primeiro_valor(item, "nomeOrgao", "nome_orgao")), character(1))),
    advogados = .sem_invisiveis(vapply(itens_coletados, juntar_advogados, character(1))),
    texto = .limpar_texto(vapply(itens_coletados, function(item) as.character(primeiro_valor(item, "texto")), character(1))),
    link = vapply(itens_coletados, function(item) as.character(primeiro_valor(item, "link")), character(1)),
    hash = vapply(itens_coletados, function(item) as.character(primeiro_valor(item, "hash")), character(1)),
    id = vapply(itens_coletados, function(item) as.character(primeiro_valor(item, "id")), character(1))
  )
  tabela$decisao <- classificar_decisao(tabela$documento, tabela$texto)
  tabela$copias <- rep(1L, nrow(tabela))
  tabela <- tabela[, .COLUNAS_DO_DJEN]
  if (isTRUE(juntar_mesmo_ato)) tabela <- .juntar_mesmo_ato(tabela)
  attr(tabela, "falha") <- falha
  if (parou_no_limite) attr(tabela, "limite_paginas") <- max_paginas
  tabela
}

.DJEN_MAXIMO_POR_PAGINA <- 1000L
.DJEN_TETO_DA_CONTAGEM <- 10000L

.COLUNAS_DO_DJEN <- c("data", "tribunal", "numero", "tipo", "documento", "decisao", "classe", "orgao",
                      "advogados", "texto", "link", "hash", "id", "copias")

# Linhas do mesmo ato (mesmo processo, dia e texto) viram uma: a primeira, com os
# advogados de todas e `copias` somadas. Linha sem texto fica sozinha (nao da' para
# dizer que e' o mesmo ato). A ordem e' a da primeira aparicao.
.juntar_mesmo_ato <- function(tabela) {
  if (!nrow(tabela) || !all(c("numero", "data", "texto") %in% names(tabela))) return(tabela)
  if (!"copias" %in% names(tabela)) tabela$copias <- rep(1L, nrow(tabela))
  tem_texto <- !is.na(tabela$texto) & nzchar(trimws(tabela$texto))
  chave_do_ato <- paste(tabela$numero, tabela$data, tabela$texto, sep = "\r")
  chave_do_ato[!tem_texto] <- paste0("\rsem texto\r", seq_len(nrow(tabela)))[!tem_texto]
  if (!anyDuplicated(chave_do_ato)) return(tabela)
  linhas_de_cada_ato <- split(seq_len(nrow(tabela)), factor(chave_do_ato, levels = unique(chave_do_ato)))
  primeira_linha <- unname(vapply(linhas_de_cada_ato, function(linhas) linhas[1], integer(1)))
  juntas <- tabela[primeira_linha, ]
  juntas$copias <- unname(vapply(linhas_de_cada_ato, function(linhas) sum(tabela$copias[linhas]), integer(1)))
  if ("advogados" %in% names(tabela)) {
    juntas$advogados <- unname(vapply(linhas_de_cada_ato, function(linhas) {
      nomes <- unlist(strsplit(tabela$advogados[linhas][!is.na(tabela$advogados[linhas])], "; ", fixed = TRUE))
      if (!length(nomes)) NA_character_ else paste(unique(nomes), collapse = "; ")
    }, character(1)))
  }
  rownames(juntas) <- NULL
  juntas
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
