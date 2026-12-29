# Complemento do proprio tribunal (TRE-PA, TJDFT, TRT2, TRT23). Respostas
# INVENTADAS no desenho das reais; nenhuma consulta vai para a rede.

NUMERO_TREPA_ZONA <- "0600001-85.2023.6.14.0012"
NUMERO_TJDFT <- "0700001-00.2025.8.07.0000"
NUMERO_TRT23 <- "0000001-00.2025.5.23.0005"
NUMERO_TRT2 <- "1000001-00.2024.5.02.0066"
NUMERO_TJPE_SEM_COMPLEMENTO <- "1234567-89.2024.8.17.0001"

resposta_html <- function(texto) {
  httr2::response(status_code = 200, headers = list(`Content-Type` = "text/html; charset=utf-8"),
                  body = charToRaw(texto))
}

esquecer_listas <- function() {
  if (exists("listas_de_aptos", envir = .rjud_estado)) rm("listas_de_aptos", envir = .rjud_estado)
}

# Simula as fontes dos tribunais: `respostas` e' uma funcao(url, corpo) que
# devolve a resposta. Guarda as URLs e os corpos pedidos.
simular_tribunal <- function(respostas, env = parent.frame()) {
  chamadas <- new.env()
  chamadas$urls <- character()
  chamadas$corpos <- list()
  local_mocked_bindings(
    .complemento_pedir = function(url, corpo = NULL, tempo_limite = 60) {
      chamadas$urls <- c(chamadas$urls, url)
      chamadas$corpos[[length(chamadas$corpos) + 1]] <- corpo
      respostas(url, corpo)
    },
    .env = env
  )
  chamadas
}

TREPA_1G <- paste0(
  '{"content":[{"nrProcesso":"0600001-85.2023.6.14.0012","assunto":"Direitos Politicos",',
  '"dataTransitadoJulgado":"2024-03-01 10:00:00","dsOrgaoJulgador":"012a ZONA ELEITORAL",',
  '"objeto":"Retificacao de autuacao \\nRestabelecimento dos Direitos Politicos","poloAtivo":"INTERESSADO - FULANO DE TAL",',
  '"poloPassivo":"N/A","sigilo":"NAO","tipoDecisao":"Julgamento"}],"totalElements":1}'
)
TREPA_VAZIO <- '{"content":[],"totalElements":0}'

test_that("sigla e alias dos TREs: TRE-PA, como o DataJud e o DJEN escrevem", {
  expect_equal(sigla_por_numero(NUMERO_TREPA_ZONA), "TRE-PA")
  expect_equal(sigla_por_numero("0600001-85.2023.6.07.0000"), "TRE-DF")
  expect_equal(.datajud_alias(NUMERO_TREPA_ZONA), "api_publica_tre-pa")
  expect_null(sigla_por_numero("0600001-85.2023.6.28.0000"))  # nao existe TRE 28
})

test_that("TRE-PA: processo de zona vem do 1o grau, com partes, objeto e transito", {
  esquecer_listas()
  chamadas <- simular_tribunal(function(url, corpo) resposta_json(TREPA_1G))
  processo <- acompanhar(NUMERO_TREPA_ZONA, fontes = "tribunal")

  expect_equal(length(chamadas$urls), 1)
  expect_match(chamadas$urls, "processos-1g?nrProcesso=0600001-85.2023.6.14.0012", fixed = TRUE)
  # A quebra de linha que o TRE-PA manda no meio vira espaco.
  expect_equal(processo$dados$objeto, "Retificacao de autuacao Restabelecimento dos Direitos Politicos")
  expect_equal(processo$dados$polo_ativo, "INTERESSADO - FULANO DE TAL")
  expect_true(is.na(processo$dados$polo_passivo))  # "N/A" vira NA
  expect_equal(processo$dados$transito_em_julgado, as.Date("2024-03-01"))
  expect_equal(processo$fontes, "tre-pa")
  expect_length(processo$erros, 0)
  expect_output(print(processo), "Transito em julgado: 2024-03-01")
})

test_that("TRE-PA: sem achar no 1o grau, procura no 2o; sem achar em nenhum, so' NA", {
  esquecer_listas()
  chamadas <- simular_tribunal(function(url, corpo) {
    if (grepl("processos-1g", url, fixed = TRUE)) resposta_json(TREPA_VAZIO) else resposta_json(TREPA_1G)
  })
  dados <- acompanhar(NUMERO_TREPA_ZONA, fontes = "tribunal")$dados
  expect_equal(length(chamadas$urls), 2)
  expect_match(chamadas$urls[2], "processos-2g", fixed = TRUE)
  expect_equal(dados$transito_em_julgado, as.Date("2024-03-01"))

  simular_tribunal(function(url, corpo) resposta_json(TREPA_VAZIO))
  processo <- acompanhar(NUMERO_TREPA_ZONA, fontes = "tribunal")
  expect_true(is.na(processo$dados$objeto))
  expect_length(processo$erros, 0)
})

TJDFT_DECISOES <- paste0(
  '{"hits":{"value":3},"registros":[',
  '{"base":"decisoes","subbase":"decisoes-monocraticas","processo":"0700001-00.2025.8.07.0000",',
  '"dataPublicacao":"2025-03-25T03:00:00.000Z","nomeRelator":"RELATORA INVENTADA",',
  '"descricaoOrgaoJulgador":"8a Turma Civel","ementa":"Decisao liminar inventada",',
  '"inteiroTeor":"Texto inteiro inventado","possuiInteiroTeor":false},',
  '{"base":"acordaos","subbase":"acordaos","processo":"0700001-00.2025.8.07.0000",',
  '"dataJulgamento":"2025-06-17T03:00:00.000Z","dataPublicacao":"2025-07-02T03:00:00.000Z",',
  '"nomeRelator":"RELATORA INVENTADA","descricaoOrgaoJulgador":"8a TURMA CIVEL",',
  '"ementa":"AGRAVO DE INSTRUMENTO. RECURSO DESPROVIDO.","decisao":"Recurso conhecido e desprovido. Unanime",',
  '"possuiInteiroTeor":true}]}'
)

test_that("TJDFT: as decisoes do processo, mais recente primeiro", {
  esquecer_listas()
  chamadas <- simular_tribunal(function(url, corpo) resposta_json(TJDFT_DECISOES))
  processo <- acompanhar(NUMERO_TJDFT, fontes = "tribunal")

  expect_equal(chamadas$corpos[[1]]$termosAcessorios[[1]],
               list(campo = "processo", valor = "0700001-00.2025.8.07.0000"))
  decisoes <- processo$decisoes
  expect_equal(nrow(decisoes), 2)
  expect_equal(decisoes$tipo, c("Ac\u00f3rd\u00e3o", "Decis\u00e3o monocr\u00e1tica"))
  expect_equal(decisoes$data_julgamento, as.Date(c("2025-06-17", NA)))
  expect_equal(decisoes$data_publicacao, as.Date(c("2025-07-02", "2025-03-25")))
  expect_equal(decisoes$resultado[1], "Recurso conhecido e desprovido. Unanime")
  expect_equal(decisoes$inteiro_teor[2], "Texto inteiro inventado")
  expect_equal(attr(decisoes, "total_no_tjdft"), 3L)  # o TJDFT tinha mais do que veio
  expect_equal(processo$fontes, "tjdft")
  expect_output(print(processo), "Decisoes (TJDFT): 2", fixed = TRUE)
})

test_that("TJDFT: le de 40 em 40 ate' a pagina incompleta", {
  registro <- function(indice) {
    sprintf('{"subbase":"acordaos","dataJulgamento":"2025-01-%02dT03:00:00.000Z","decisao":"Resultado %d"}',
            (indice %% 28) + 1, indice)
  }
  pagina <- function(indices) {
    resposta_json(paste0('{"hits":{"value":41},"registros":[',
                         paste(vapply(indices, registro, character(1)), collapse = ","), "]}"))
  }
  chamadas <- simular_tribunal(function(url, corpo) {
    if (corpo$pagina == 0L) pagina(1:40) else pagina(41)
  })
  decisoes <- acompanhar(NUMERO_TJDFT, fontes = "tribunal")$decisoes
  expect_equal(vapply(chamadas$corpos, function(corpo) corpo$pagina, integer(1)), c(0L, 1L))
  expect_equal(chamadas$corpos[[1]]$tamanho, 40L)
  expect_equal(nrow(decisoes), 41)
  expect_null(attr(decisoes, "total_no_tjdft"))  # veio tudo
})

test_that("o erro traz a explicacao que o tribunal mandou", {
  simular_tribunal(function(url, corpo) {
    resposta_json(paste0('{"message":["O tamanho m\u00e1ximo permitido \u00e9 de 40 documentos"],',
                         '"error":"Bad Request","statusCode":400}'), status = 400)
  })
  processo <- acompanhar(NUMERO_TJDFT, fontes = "tribunal")
  expect_equal(processo$erros[["tjdft"]],
               "TJDFT respondeu HTTP 400: O tamanho m\u00e1ximo permitido \u00e9 de 40 documentos")
})

test_that("fonte do tribunal fora do ar: so' nao vem, e o motivo fica em $erros", {
  esquecer_listas()
  simular_tribunal(function(url, corpo) resposta_json('{"erro":"indisponivel"}', status = 500))
  processo <- acompanhar(NUMERO_TJDFT, fontes = "tribunal")
  expect_equal(nrow(processo$decisoes), 0)
  expect_match(processo$erros[["tjdft"]], "TJDFT respondeu HTTP 500")
  expect_false("tjdft" %in% processo$fontes)
  expect_true(all(.COLUNAS_DO_COMPLEMENTO %in% names(processo$dados)))
  expect_output(print(processo), "tjdft: TJDFT respondeu HTTP 500")

  simular_tribunal(function(url, corpo) resposta_html("<html>manutencao</html>"))
  processo <- acompanhar(NUMERO_TJDFT, fontes = "tribunal")
  expect_match(processo$erros[["tjdft"]], "TJDFT nao devolveu JSON")
})

test_that("tribunal sem complemento: nenhuma consulta a mais, e as colunas vem com NA", {
  chamadas <- simular_tribunal(function(url, corpo) stop("nao devia consultar"))
  processo <- acompanhar(NUMERO_TJPE_SEM_COMPLEMENTO, fontes = "tribunal")
  expect_equal(length(chamadas$urls), 0)
  expect_true(all(.COLUNAS_DO_COMPLEMENTO %in% names(processo$dados)))
  expect_true(all(is.na(unlist(processo$dados[, .COLUNAS_DO_COMPLEMENTO]))))
  expect_length(processo$erros, 0)

  # Sem "tribunal" em fontes, nem as colunas entram.
  sem_tribunal <- acompanhar(NUMERO_TREPA_ZONA, fontes = character(0))
  expect_false("objeto" %in% names(sem_tribunal$dados))
})

# Lista do TRT23: comeca com BOM e tem "false" no meio, como a real.
TRT23_LISTA <- paste0(
  "\ufeff[",
  '{"origem_estatistica":"PJE (eletronicos)","processo":"0000001-00.2025.5.23.0005",',
  '"ocorrencia":"Processos com instrucao processual encerrada aguardando prolacao de sentenca",',
  '"data":"13\\/11\\/2025","magistrado":"JUIZ INVENTADO"},',
  'false,false,',
  '{"origem_estatistica":"PJE (eletronicos)","processo":"0000002-00.2025.5.23.0005",',
  '"ocorrencia":"Embargos de declaracao pendentes com o Juiz","data":"01\\/12\\/2025",',
  '"magistrado":"JUIZA INVENTADA"}]'
)

test_that("TRT23: a situacao, desde quando e o magistrado; a lista e' baixada uma vez", {
  esquecer_listas()
  chamadas <- simular_tribunal(function(url, corpo) resposta_json(TRT23_LISTA))
  processo <- acompanhar(NUMERO_TRT23, fontes = "tribunal")
  dados <- processo$dados
  expect_equal(dados$aguardando, "Processos com instrucao processual encerrada aguardando prolacao de sentenca")
  expect_equal(dados$aguardando_desde, as.Date("2025-11-13"))
  expect_equal(dados$aguardando_magistrado, "JUIZ INVENTADO")
  expect_equal(dados$aguardando_lista, "TRT23 (lista atual)")
  expect_output(print(processo), "Aguardando: Processos com instrucao", fixed = TRUE)

  # Outro processo do TRT23 na mesma sessao: nao baixa de novo. Fora da lista: NA, sem erro.
  outro <- acompanhar("0000009-00.2025.5.23.0005", fontes = "tribunal")
  expect_equal(length(chamadas$urls), 1)
  expect_true(is.na(outro$dados$aguardando))
  expect_length(outro$erros, 0)
  esquecer_listas()
})

test_that("TRT23 fora do ar: num lote, nao tenta de novo a cada processo", {
  esquecer_listas()
  chamadas <- simular_tribunal(function(url, corpo) resposta_json("{}", status = 503))
  primeiro <- acompanhar(NUMERO_TRT23, fontes = "tribunal")
  segundo <- acompanhar("0000009-00.2025.5.23.0005", fontes = "tribunal")
  expect_equal(length(chamadas$urls), 1)
  expect_match(primeiro$erros[["trt23"]], "TRT23 respondeu HTTP 503")
  expect_match(segundo$erros[["trt23"]], "TRT23 respondeu HTTP 503")
  esquecer_listas()
})

TRT2_G1 <- paste0(
  '[{"vara":"Sao Paulo - 66a Vara","item":"Processos com instrucao processual encerrada aguardando',
  ' prolacao de sentenca","processo":"1000001-00.2024.5.02.0066","magistrado":"JUIZ INVENTADO",',
  '"data":"11\\/03\\/25"}]'
)
TRT2_G2 <- paste0(
  '[{"vara":"","item":"Processos pendentes com o relator - no prazo - recursos",',
  '"processo":"1000002-00.2024.5.02.0032","magistrado":"DESEMBARGADORA INVENTADA","data":"07\\/07\\/25"}]'
)

test_that("TRT2: os meses de antes, do mais recente para tras", {
  expect_equal(.meses_anteriores(as.Date("2026-12-18"), 2), list(c(2026L, 11L), c(2026L, 10L)))
  expect_equal(.meses_anteriores(as.Date("2027-01-05"), 2), list(c(2026L, 12L), c(2026L, 11L)))
})

test_that("TRT2: mes ainda nao publicado passa para o anterior", {
  chamadas <- simular_tribunal(function(url, corpo) {
    if (grepl("%5Bmes%5D=11", url, fixed = TRUE)) resposta_html("Arquivo n\u00e3o encontrado!") else resposta_json(TRT2_G1)
  })
  lista <- .baixar_lista_do_trt2("1", hoje = as.Date("2026-12-18"))
  expect_equal(length(chamadas$urls), 2)
  expect_match(chamadas$urls[1], "tx_trtexport_export%5Bano%5D=2026&tx_trtexport_export%5Bmes%5D=11", fixed = TRUE)
  expect_match(chamadas$urls[2], "%5Bmes%5D=10", fixed = TRUE)
  expect_equal(lista$nome, "TRT2 10/2026 (1o grau)")
  expect_equal(lista$tabela$aguardando_desde, as.Date("2025-03-11"))

  simular_tribunal(function(url, corpo) resposta_html("Arquivo n\u00e3o encontrado!"))
  expect_error(.baixar_lista_do_trt2("1", hoje = as.Date("2026-12-18")), "nao esta' publicada")
})

test_that("TRT2: procura no 1o grau e, se nao achar, no 2o", {
  esquecer_listas()
  chamadas <- simular_tribunal(function(url, corpo) {
    if (grepl("2a-instancia", url, fixed = TRUE)) resposta_json(TRT2_G2) else resposta_json(TRT2_G1)
  })
  na_vara <- acompanhar(NUMERO_TRT2, fontes = "tribunal")$dados
  expect_equal(na_vara$aguardando_desde, as.Date("2025-03-11"))
  expect_match(na_vara$aguardando_lista, "^TRT2 [0-9]{2}/[0-9]{4} \\(1o grau\\)$")
  expect_equal(length(chamadas$urls), 1)  # achou no 1o grau: nem baixou o 2o

  no_tribunal <- acompanhar("1000002-00.2024.5.02.0032", fontes = "tribunal")$dados
  expect_equal(no_tribunal$aguardando, "Processos pendentes com o relator - no prazo - recursos")
  expect_equal(no_tribunal$aguardando_magistrado, "DESEMBARGADORA INVENTADA")
  expect_equal(length(chamadas$urls), 2)
  esquecer_listas()
})

test_that("datas brasileiras viram ISO; o resto vira NA", {
  expect_equal(.data_brasileira_para_iso("13/11/2025"), "2025-11-13")
  expect_equal(.data_brasileira_para_iso("11/03/25"), "2025-03-11")
  expect_true(is.na(.data_brasileira_para_iso("N/A")))
  expect_true(is.na(.data_brasileira_para_iso(NA_character_)))
})

test_that("resumo do lote traz transito, aguardando e quantas decisoes", {
  esquecer_listas()
  simular_tribunal(function(url, corpo) resposta_json(TREPA_1G))
  tabela <- acompanhar_lote(NUMERO_TREPA_ZONA, pausa = 0, progresso = FALSE, fontes = "tribunal")
  expect_equal(tabela$transito_em_julgado, as.Date("2024-03-01"))
  expect_true(is.na(tabela$aguardando_desde))
  expect_equal(tabela$n_decisoes, 0L)
})

test_that("monitorar consulta so' DataJud e DJEN, a menos que fontes seja informado", {
  fontes_pedidas <- list()
  local_mocked_bindings(acompanhar = function(numero, fontes = c("datajud", "djen", "tribunal"), ...) {
    fontes_pedidas[[length(fontes_pedidas) + 1]] <<- fontes
    NULL
  })
  arquivo <- tempfile(fileext = ".rds")
  suppressMessages(monitorar(NUMERO_TJPE_SEM_COMPLEMENTO, arquivo = arquivo, progresso = FALSE))
  suppressMessages(monitorar(NUMERO_TJPE_SEM_COMPLEMENTO, arquivo = arquivo, progresso = FALSE,
                             fontes = c("datajud", "tribunal")))
  expect_equal(fontes_pedidas, list(c("datajud", "djen"), c("datajud", "tribunal")))
  unlink(arquivo)
})
