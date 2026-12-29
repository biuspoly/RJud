# Fontes de um tribunal so', que completam o DataJud e o DJEN quando o processo
# e' de la'. Todas abertas, sem chave e sem login. Se uma delas falhar, o
# acompanhar() segue sem ela e guarda o motivo em $erros.
#
# - TRE-PA: API de transparencia do PJe (partes, objeto, transito em julgado).
# - TJDFT: API publica de jurisprudencia (acordaos e decisoes do processo).
# - TRT2 e TRT23: listas de processos aptos a julgamento (Provimento CGJT,
#   art. 62), com a situacao, a data desde quando aguarda e o magistrado.

.TREPA_URL <- "https://apps-pa.tre-pa.jus.br/transparencia/api/v1/pje"
.TJDFT_URL <- "https://jurisdf.tjdft.jus.br/api/v1/pesquisa"
.TRT23_URL <- "https://portal.trt23.jus.br/portal/reports/processos_aptos_julgamento.json"
.TRT2_PAGINA_DO_GRAU <- c(
  "1" = paste0("https://ww2.trt2.jus.br/transparencia/resultados-e-indicadores/dados-estatisticos/",
               "1a-instancia/processos-aptos-a-julgamento-consolidacao-dos-provimentos-da-",
               "corregedoria-geral-da-justica-do-trabalho-cgjt-artigo-62-1"),
  "2" = paste0("https://ww2.trt2.jus.br/transparencia/resultados-e-indicadores/dados-estatisticos/",
               "2a-instancia/processos-aptos-a-julgamento-consolidacao-dos-provimentos-da-",
               "corregedoria-geral-da-justica-do-trabalho-cgjt-artigo-62-1/processos-aptos-a-julgamento")
)

# O TJDFT devolve no maximo 40 decisoes por pagina ("O tamanho maximo permitido
# e' de 40 documentos"); o RJud le ate' 5 paginas.
.TJDFT_DECISOES_POR_PAGINA <- 40L
.TJDFT_PAGINAS_MAXIMAS <- 5L
# O TRT2 publica a lista do mes depois que ele acaba: tenta o mes passado e o retrasado.
.TRT2_MESES_PARA_TRAS <- 2L
# Lista que nao baixou: nao tenta de novo por 10 minutos (num lote, nao insiste a cada processo).
.MINUTOS_ANTES_DE_TENTAR_DE_NOVO <- 10

# Colunas que o complemento acrescenta em $dados. Entram sempre (NA quando o
# tribunal nao tem complemento), para $dados ter as mesmas colunas em todo processo.
.COLUNAS_DO_COMPLEMENTO <- c("objeto", "polo_ativo", "polo_passivo", "transito_em_julgado",
                             "aguardando", "aguardando_desde", "aguardando_magistrado",
                             "aguardando_lista")

# As colunas de data, entre as do complemento: saem como Date.
.DATAS_DO_COMPLEMENTO <- c("transito_em_julgado", "aguardando_desde")

.dados_do_complemento_vazios <- function() {
  colunas <- stats::setNames(rep(list(NA_character_), length(.COLUNAS_DO_COMPLEMENTO)),
                             .COLUNAS_DO_COMPLEMENTO)
  for (coluna in .DATAS_DO_COMPLEMENTO) colunas[[coluna]] <- .data_vazia()
  tibble::as_tibble(colunas)
}

.decisoes_vazias <- function() {
  tibble::tibble(data_julgamento = .data_vazia(0), data_publicacao = .data_vazia(0),
                 tipo = character(0), orgao = character(0), relator = character(0),
                 resultado = character(0), ementa = character(0), inteiro_teor = character(0))
}

# Qual complemento vale para o numero: o nome (vai para $fontes e $erros) e a
# funcao que consulta. NULL quando o tribunal nao tem.
.complemento_do_tribunal <- function(numero) {
  sigla <- sigla_por_numero(numero)
  if (is.null(sigla)) return(NULL)
  if (sigla == "TRE-PA") return(list(nome = "tre-pa", consultar = .complemento_trepa))
  if (sigla == "TJDFT") return(list(nome = "tjdft", consultar = .complemento_tjdft))
  if (sigla == "TRT2") return(list(nome = "trt2", consultar = .complemento_trt2))
  if (sigla == "TRT23") return(list(nome = "trt23", consultar = .complemento_trt23))
  NULL
}

.complemento_pedir <- function(url, corpo = NULL, tempo_limite = 60) {
  requisicao <- httr2::request(url) |>
    httr2::req_user_agent(sprintf("RJud/%s (+https://github.com/biuspoly/RJud)",
                                  utils::packageVersion("RJud"))) |>
    httr2::req_timeout(tempo_limite) |>
    httr2::req_retry(max_tries = 2) |>
    httr2::req_error(is_error = function(resposta) FALSE)
  if (!is.null(corpo)) requisicao <- httr2::req_body_json(requisicao, corpo)
  httr2::req_perform(requisicao)
}

# O JSON da resposta, ou erro com o motivo (HTTP diferente de 200, com a
# explicacao que o tribunal mandar; ou nao e' JSON). O arquivo do TRT23 comeca
# com BOM, que o jsonlite nao aceita: sai antes.
.json_do_complemento <- function(resposta, nome_da_fonte) {
  situacao <- httr2::resp_status(resposta)
  texto <- tryCatch(sub("^\ufeff", "", httr2::resp_body_string(resposta, encoding = "UTF-8")),
                    error = function(e) "")
  json <- tryCatch(jsonlite::fromJSON(texto, simplifyVector = FALSE), error = function(e) NULL)
  if (situacao != 200) {
    explicacao <- if (is.list(json)) .texto_ou_na(unlist(json$message %||% json$mensagem)) else NA_character_
    complemento <- if (is.na(explicacao)) "" else paste0(": ", substr(explicacao, 1, 150))
    stop(sprintf("%s respondeu HTTP %s%s", nome_da_fonte, situacao, complemento), call. = FALSE)
  }
  if (is.null(json)) stop(sprintf("%s nao devolveu JSON", nome_da_fonte), call. = FALSE)
  json
}

# Texto do campo, ou NA quando vem vazio ou "N/A".
.texto_ou_na <- function(valor) {
  if (is.null(valor) || !length(valor) || is.na(valor[[1]])) return(NA_character_)
  texto <- trimws(as.character(valor[[1]]))
  if (!nzchar(texto) || toupper(texto) == "N/A") NA_character_ else texto
}

# Campo curto (objeto, partes) numa linha so': o TRE-PA manda quebra de linha no meio.
.em_uma_linha <- function(texto) {
  if (is.na(texto)) texto else trimws(gsub("\\s*\n\\s*", " ", texto))
}

# "13/11/2025" ou "11/03/25" -> "2025-11-13" / "2025-03-11". Outra coisa vira NA.
.data_brasileira_para_iso <- function(texto) {
  partes <- regmatches(texto, regexec("^([0-9]{2})/([0-9]{2})/([0-9]{2}|[0-9]{4})$", trimws(texto %||% "")))[[1]]
  if (!length(partes)) return(NA_character_)
  ano <- if (nchar(partes[4]) == 2) paste0("20", partes[4]) else partes[4]
  sprintf("%s-%s-%s", ano, partes[3], partes[2])
}

# ---- TRE-PA ------------------------------------------------------------------

# Processo de zona eleitoral (origem diferente de 0000) esta' no 1o grau; o do
# proprio TRE, no 2o. Se nao achar onde esperava, procura no outro.
.complemento_trepa <- function(numero) {
  numero_formatado <- .formatar_cnj(numero)
  da_zona <- substr(.so_digitos(numero), 17, 20) != "0000"
  graus <- if (da_zona) c("1g", "2g") else c("2g", "1g")
  for (grau in graus) {
    url <- sprintf("%s/processos-%s?nrProcesso=%s&page=0&size=5", .TREPA_URL, grau, numero_formatado)
    json <- .json_do_complemento(.complemento_pedir(url), "TRE-PA")
    registros <- json$content %||% list()
    if (!length(registros)) next
    registro <- registros[[1]]
    transito <- .texto_ou_na(registro$dataTransitadoJulgado)
    return(list(dados = tibble::tibble(
      objeto = .em_uma_linha(.texto_ou_na(registro$objeto)),
      polo_ativo = .em_uma_linha(.texto_ou_na(registro$poloAtivo)),
      polo_passivo = .em_uma_linha(.texto_ou_na(registro$poloPassivo)),
      transito_em_julgado = .ler_datas(transito)$data
    )))
  }
  list(dados = tibble::tibble())
}

# ---- TJDFT -------------------------------------------------------------------

.TIPO_DA_SUBBASE <- c("acordaos" = "Ac\u00f3rd\u00e3o",
                      "decisoes-monocraticas" = "Decis\u00e3o monocr\u00e1tica")

# Le pagina por pagina ate' vir uma incompleta (a ultima) ou chegar ao limite.
.complemento_tjdft <- function(numero) {
  registros <- list()
  total <- NA_integer_
  for (pagina in seq_len(.TJDFT_PAGINAS_MAXIMAS) - 1L) {
    corpo <- list(query = "",
                  termosAcessorios = list(list(campo = "processo", valor = .formatar_cnj(numero))),
                  pagina = pagina, tamanho = .TJDFT_DECISOES_POR_PAGINA)
    json <- .json_do_complemento(.complemento_pedir(.TJDFT_URL, corpo), "TJDFT")
    # A resposta real manda hits = {"value": n}; a documentacao mostra hits = n.
    total_de_registros <- if (is.list(json$hits)) json$hits$value else json$hits
    total <- suppressWarnings(as.integer(total_de_registros %||% NA))
    registros_da_pagina <- json$registros %||% list()
    registros <- c(registros, registros_da_pagina)
    if (length(registros_da_pagina) < .TJDFT_DECISOES_POR_PAGINA) break
    if (!is.na(total) && length(registros) >= total) break
  }
  if (!length(registros)) return(list(dados = tibble::tibble(), decisoes = .decisoes_vazias()))
  # O TJDFT grava a meia-noite de Brasilia em UTC ("2025-03-25T03:00:00.000Z"): o dia
  # escrito e' o dia certo.
  data_do_registro <- function(registro, campo) {
    data <- .texto_ou_na(registro[[campo]])
    if (is.na(data)) NA_character_ else substr(data, 1, 10)
  }
  tipo_do_registro <- function(registro) {
    subbase <- .texto_ou_na(registro$subbase)
    if (!is.na(subbase) && subbase %in% names(.TIPO_DA_SUBBASE)) unname(.TIPO_DA_SUBBASE[subbase]) else subbase
  }
  decisoes <- tibble::tibble(
    data_julgamento = as.Date(vapply(registros, data_do_registro, character(1), campo = "dataJulgamento")),
    data_publicacao = as.Date(vapply(registros, data_do_registro, character(1), campo = "dataPublicacao")),
    tipo = vapply(registros, tipo_do_registro, character(1)),
    orgao = vapply(registros, function(registro) .texto_ou_na(registro$descricaoOrgaoJulgador), character(1)),
    relator = vapply(registros, function(registro) .texto_ou_na(registro$nomeRelator), character(1)),
    resultado = vapply(registros, function(registro) .texto_ou_na(registro$decisao), character(1)),
    ementa = vapply(registros, function(registro) .texto_ou_na(registro$ementa), character(1)),
    inteiro_teor = vapply(registros, function(registro) .texto_ou_na(registro$inteiroTeor), character(1))
  )
  data_para_ordenar <- decisoes$data_julgamento
  data_para_ordenar[is.na(data_para_ordenar)] <- decisoes$data_publicacao[is.na(data_para_ordenar)]
  decisoes <- decisoes[order(data_para_ordenar, decreasing = TRUE), ]
  if (!is.na(total) && total > nrow(decisoes)) attr(decisoes, "total_no_tjdft") <- total
  list(dados = tibble::tibble(), decisoes = decisoes)
}

# ---- Listas de aptos a julgamento (TRT2 e TRT23) ----------------------------

# A lista guardada na sessao, ou baixada agora. Falha fica guardada por 10
# minutos: os processos seguintes de um lote recebem o mesmo erro sem baixar de novo.
.lista_guardada <- function(chave, baixar) {
  guardadas <- .rjud_estado$listas_de_aptos %||% list()
  guardada <- guardadas[[chave]]
  if (!is.null(guardada$tabela)) return(guardada)
  if (!is.null(guardada$erro) &&
      difftime(Sys.time(), guardada$tentou_em, units = "mins") < .MINUTOS_ANTES_DE_TENTAR_DE_NOVO) {
    stop(guardada$erro, call. = FALSE)
  }
  resultado <- tryCatch(baixar(), error = function(e) list(erro = conditionMessage(e)))
  resultado$tentou_em <- Sys.time()
  guardadas[[chave]] <- resultado
  .rjud_estado$listas_de_aptos <- guardadas
  if (!is.null(resultado$erro)) stop(resultado$erro, call. = FALSE)
  resultado
}

# Linhas da lista em tabela: processo, aguardando, aguardando_desde, aguardando_magistrado.
# Entradas que nao sao processo (o TRT23 manda "false" no meio) ficam de fora.
.tabela_de_aptos <- function(itens, campo_da_situacao) {
  itens <- Filter(function(item) is.list(item) && !is.null(item$processo), itens)
  tibble::tibble(
    processo = vapply(itens, function(item) .formatar_cnj(as.character(item$processo)), character(1)),
    aguardando = vapply(itens, function(item) .texto_ou_na(item[[campo_da_situacao]]), character(1)),
    aguardando_desde = as.Date(vapply(itens, function(item) .data_brasileira_para_iso(.texto_ou_na(item$data)), character(1))),
    aguardando_magistrado = vapply(itens, function(item) .texto_ou_na(item$magistrado), character(1))
  )
}

# A linha do processo na lista (a que aguarda ha' mais tempo, se houver mais de
# uma), com a coluna aguardando_lista dizendo de que lista veio.
.procurar_na_lista <- function(tabela, numero, nome_da_lista) {
  linhas <- tabela[tabela$processo == .formatar_cnj(numero), ]
  if (!nrow(linhas)) return(NULL)
  linhas <- linhas[order(linhas$aguardando_desde), ]
  linha <- linhas[1, ]
  linha$aguardando_lista <- nome_da_lista
  linha[, c("aguardando", "aguardando_desde", "aguardando_magistrado", "aguardando_lista")]
}

.complemento_trt23 <- function(numero) {
  lista <- .lista_guardada("trt23", function() {
    json <- .json_do_complemento(.complemento_pedir(.TRT23_URL, tempo_limite = 120), "TRT23")
    list(tabela = .tabela_de_aptos(json, "ocorrencia"), nome = "TRT23 (lista atual)")
  })
  linha <- .procurar_na_lista(lista$tabela, numero, lista$nome)
  list(dados = if (is.null(linha)) tibble::tibble() else linha)
}

.url_do_trt2 <- function(grau, ano, mes) {
  parametros <- c(action = "export", controller = "Export", grau = grau, ano = ano,
                  mes = sprintf("%02d", mes), tipo = "json")
  consulta <- paste0("tx_trtexport_export%5B", names(parametros), "%5D=", parametros, collapse = "&")
  paste0(.TRT2_PAGINA_DO_GRAU[[grau]], "?", consulta, "&type=476")
}

# Os meses antes de `hoje`, do mais recente para tras: list(c(ano, mes), ...).
.meses_anteriores <- function(hoje, quantos) {
  ano <- as.integer(format(hoje, "%Y"))
  mes <- as.integer(format(hoje, "%m"))
  meses <- list()
  for (passo in seq_len(quantos)) {
    mes <- mes - 1L
    if (mes == 0L) {
      mes <- 12L
      ano <- ano - 1L
    }
    meses[[passo]] <- c(ano, mes)
  }
  meses
}

# A lista do ultimo mes publicado do grau. Mes ainda nao publicado vem como
# pagina "Arquivo nao encontrado!" (HTML): passa para o mes anterior.
.baixar_lista_do_trt2 <- function(grau, hoje = Sys.Date()) {
  for (ano_e_mes in .meses_anteriores(hoje, .TRT2_MESES_PARA_TRAS)) {
    resposta <- .complemento_pedir(.url_do_trt2(grau, ano_e_mes[1], ano_e_mes[2]), tempo_limite = 180)
    situacao <- httr2::resp_status(resposta)
    if (situacao != 200) stop(sprintf("TRT2 respondeu HTTP %s", situacao), call. = FALSE)
    if (!grepl("json", httr2::resp_content_type(resposta) %||% "", fixed = TRUE)) next
    json <- .json_do_complemento(resposta, "TRT2")
    nome <- sprintf("TRT2 %02d/%d (%so grau)", ano_e_mes[2], ano_e_mes[1], grau)
    return(list(tabela = .tabela_de_aptos(json, "item"), nome = nome))
  }
  stop(sprintf("TRT2: a lista do %so grau nao esta' publicada nos ultimos %d meses",
               grau, .TRT2_MESES_PARA_TRAS), call. = FALSE)
}

# Procura no 1o grau e, se nao achar, no 2o (o recurso ordinario mantem o
# numero da vara). Cada lista e' baixada uma vez por sessao.
.complemento_trt2 <- function(numero) {
  for (grau in c("1", "2")) {
    lista <- .lista_guardada(paste0("trt2_g", grau), function() .baixar_lista_do_trt2(grau))
    linha <- .procurar_na_lista(lista$tabela, numero, lista$nome)
    if (!is.null(linha)) return(list(dados = linha))
  }
  list(dados = tibble::tibble())
}
