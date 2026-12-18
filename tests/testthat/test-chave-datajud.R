CHAVE_VELHA <- chave_inventada("chavevelhainventada:segredo-velho-123")
CHAVE_NOVA <- chave_inventada("chavenovainventada:segredo-novo-456")
NUMERO <- "1234567-89.2024.8.17.0001"

# Simula o DataJud (aceita so' `chave_aceita`) e a wiki (publica `chave_da_wiki`),
# contando as chamadas de cada um. A busca do recurso no STJ responde "nada" e nao
# entra na conta: estes testes sao da chave no tribunal do processo.
simular_cnj <- function(chave_aceita, chave_da_wiki, wiki_falha = FALSE, env = parent.frame()) {
  contagem <- new.env()
  contagem$chaves_usadas <- character()
  contagem$leituras_da_wiki <- 0
  local_mocked_bindings(
    .datajud_pedir = function(url, corpo_requisicao, apikey, tentativas) {
      if (grepl("api_publica_stj", url, fixed = TRUE)) return(resposta_sem_ocorrencias())
      contagem$chaves_usadas <- c(contagem$chaves_usadas, apikey)
      resposta_do_datajud(if (identical(apikey, chave_aceita)) 200 else 401)
    },
    .baixar_pagina_da_wiki = function() {
      contagem$leituras_da_wiki <- contagem$leituras_da_wiki + 1
      if (wiki_falha) stop("sem rede", call. = FALSE)
      pagina_da_wiki(chave_da_wiki)
    },
    .env = env
  )
  contagem
}

test_that("a chave sai da pagina depois de 'APIKey atual', sem pegar o exemplo", {
  expect_equal(.chave_da_pagina(pagina_da_wiki(CHAVE_NOVA)), CHAVE_NOVA)
})

test_that("pagina sem chave da' erro claro", {
  expect_error(.chave_da_pagina("<p>APIKey atual: em manutencao</p>"), "nao achei a chave")
})

test_that("so' passa por chave o base64 de 'usuario:segredo'", {
  expect_true(.chave_tem_formato(CHAVE_NOVA))
  expect_true(.chave_tem_formato(datajud_apikey_publica()))
  expect_false(.chave_tem_formato("[Chave Publica]"))
  expect_false(.chave_tem_formato(chave_inventada("textolongosemdoispontosnenhum")))
  expect_false(.chave_tem_formato(NA_character_))
  expect_false(.chave_tem_formato(c(CHAVE_NOVA, CHAVE_NOVA)))
})

test_that("ordem da chave: variavel, depois a guardada, depois a embutida", {
  limpar_chave_do_datajud()
  withr::local_envvar(DATAJUD_APIKEY = NA)
  expect_equal(datajud_apikey(), datajud_apikey_publica())

  .guardar_chave(CHAVE_NOVA)
  rm(list = ls(.rjud_estado, all.names = TRUE), envir = .rjud_estado)  # sessao nova
  expect_equal(datajud_apikey(), CHAVE_NOVA)

  Sys.setenv(DATAJUD_APIKEY = "chave_de_teste")
  expect_equal(datajud_apikey(), "chave_de_teste")
  Sys.unsetenv("DATAJUD_APIKEY")

  limpar_chave_do_datajud()
  dir.create(dirname(.arquivo_da_chave()), recursive = TRUE, showWarnings = FALSE)
  writeLines("isto nao e chave", .arquivo_da_chave())
  expect_equal(datajud_apikey(), datajud_apikey_publica())
  limpar_chave_do_datajud()
})

test_that("chave recusada: le a da wiki, tenta de novo, passa a usar e guarda", {
  limpar_chave_do_datajud()
  withr::local_envvar(DATAJUD_APIKEY = NA)
  .rjud_estado$chave <- CHAVE_VELHA
  contagem <- simular_cnj(chave_aceita = CHAVE_NOVA, chave_da_wiki = CHAVE_NOVA)

  expect_message(resultado <- datajud_processo(NUMERO), "trocou a chave")
  expect_equal(nrow(resultado$movimentos), 1)
  expect_equal(contagem$chaves_usadas, c(CHAVE_VELHA, CHAVE_NOVA))
  expect_equal(datajud_apikey(), CHAVE_NOVA)
  expect_equal(readLines(.arquivo_da_chave()), CHAVE_NOVA)

  # O processo seguinte (num lote) ja' sai com a chave nova, sem ler a wiki nem avisar de novo.
  expect_silent(datajud_processo(NUMERO))
  expect_equal(contagem$chaves_usadas, c(CHAVE_VELHA, CHAVE_NOVA, CHAVE_NOVA))
  expect_equal(contagem$leituras_da_wiki, 1)
  limpar_chave_do_datajud()
})

test_that("chave informada em `apikey` e' usada como veio, sem procurar outra", {
  limpar_chave_do_datajud()
  withr::local_envvar(DATAJUD_APIKEY = NA)
  contagem <- simular_cnj(chave_aceita = CHAVE_NOVA, chave_da_wiki = CHAVE_NOVA)
  expect_error(datajud_processo(NUMERO, apikey = CHAVE_VELHA), "informada em `apikey`")
  expect_equal(contagem$leituras_da_wiki, 0)
  limpar_chave_do_datajud()
})

test_that("wiki fora do ar: o erro diz o motivo e a wiki nao e' relida a cada processo", {
  limpar_chave_do_datajud()
  withr::local_envvar(DATAJUD_APIKEY = NA)
  .rjud_estado$chave <- CHAVE_VELHA
  contagem <- simular_cnj(chave_aceita = CHAVE_NOVA, chave_da_wiki = CHAVE_NOVA, wiki_falha = TRUE)
  expect_error(datajud_processo(NUMERO), "nao deu \\(sem rede\\)")
  expect_error(datajud_processo(NUMERO), "401")
  expect_equal(contagem$leituras_da_wiki, 1)
  expect_false(file.exists(.arquivo_da_chave()))
  limpar_chave_do_datajud()
})

test_that("a wiki com a mesma chave recusada nao entra em laco", {
  limpar_chave_do_datajud()
  withr::local_envvar(DATAJUD_APIKEY = NA)
  .rjud_estado$chave <- CHAVE_VELHA
  contagem <- simular_cnj(chave_aceita = CHAVE_NOVA, chave_da_wiki = CHAVE_VELHA)
  expect_error(datajud_processo(NUMERO), "tambem foi recusada")
  expect_equal(contagem$chaves_usadas, CHAVE_VELHA)
  limpar_chave_do_datajud()
})

test_that("variavel DATAJUD_APIKEY velha: avisa e deixa de usa-la na sessao", {
  limpar_chave_do_datajud()
  withr::local_envvar(DATAJUD_APIKEY = NA)
  Sys.setenv(DATAJUD_APIKEY = CHAVE_VELHA)
  contagem <- simular_cnj(chave_aceita = CHAVE_NOVA, chave_da_wiki = CHAVE_NOVA)
  expect_message(datajud_processo(NUMERO), "DATAJUD_APIKEY")
  expect_equal(datajud_apikey(), CHAVE_NOVA)
  datajud_processo(NUMERO)
  expect_equal(contagem$chaves_usadas, c(CHAVE_VELHA, CHAVE_NOVA, CHAVE_NOVA))
  limpar_chave_do_datajud()
})

test_that("datajud_apikey_atualizar le a wiki e so' grava com gravar = TRUE", {
  limpar_chave_do_datajud()
  withr::local_envvar(DATAJUD_APIKEY = NA)
  simular_cnj(chave_aceita = CHAVE_NOVA, chave_da_wiki = CHAVE_NOVA)
  expect_equal(datajud_apikey_atualizar(gravar = FALSE), CHAVE_NOVA)
  expect_equal(datajud_apikey(), CHAVE_NOVA)
  expect_false(file.exists(.arquivo_da_chave()))
  datajud_apikey_atualizar()
  expect_equal(readLines(.arquivo_da_chave()), CHAVE_NOVA)
  limpar_chave_do_datajud()
})
