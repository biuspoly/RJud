# Justica Federal de Minas (TRF6 e TRF1), categorias da TPU e transito em julgado.
# Respostas INVENTADAS no desenho das reais; nada vai para a rede.

NUMERO_DE_MINAS <- "0000001-00.2015.4.01.3800"
NUMERO_DO_DF_NO_TRF1 <- "0000001-00.2015.4.01.3400"

movimento_json <- function(data, codigo, nome) {
  sprintf('{"dataHora":"%s","codigo":%s,"nome":"%s"}', data, codigo, nome)
}

ocorrencia <- function(tribunal, grau, movimentos, ajuizamento = "20150101000000") {
  paste0('{"_source":{"tribunal":"', tribunal, '","grau":"', grau, '",',
         '"classe":{"codigo":7,"nome":"Procedimento Comum"},"orgaoJulgador":{"codigo":1,"nome":"1a Vara Federal"},',
         '"dataAjuizamento":"', ajuizamento, '","movimentos":[', paste(movimentos, collapse = ","), ']}}')
}

# Simula o DataJud: `respostas` e' uma lista nomeada pelo indice (api_publica_trf6...).
simular_indices <- function(respostas, env = parent.frame()) {
  chamadas <- new.env()
  chamadas$indices <- character()
  local_mocked_bindings(
    .datajud_pedir = function(url, corpo_requisicao, apikey, tentativas) {
      indice <- sub("^.*/(api_publica_[^/]+)/_search$", "\\1", url)
      chamadas$indices <- c(chamadas$indices, indice)
      respostas[[indice]] %||% resposta_sem_ocorrencias()
    },
    .municipio_ibge = function(codigo) list(nome = NA_character_, uf = NA_character_),
    .env = env
  )
  chamadas
}

test_that("o numero de Minas (4.01.38xx) vai ao TRF6 e ao TRF1; os outros, a um so'", {
  expect_equal(.tribunais_do_numero(NUMERO_DE_MINAS), c("TRF6", "TRF1"))
  expect_equal(.datajud_aliases(NUMERO_DE_MINAS), c("api_publica_trf6", "api_publica_trf1"))
  expect_equal(.tribunais_do_numero(NUMERO_DO_DF_NO_TRF1), "TRF1")
  expect_equal(.tribunais_do_numero("0000001-00.2015.4.01.0000"), "TRF1")  # 2o grau: nao diz o estado
  expect_equal(.tribunais_do_numero("1234567-89.2024.8.17.0001"), "TJPE")
  expect_equal(.datajud_aliases("123"), character(0))
  expect_equal(sigla_por_numero(NUMERO_DE_MINAS), "TRF1")  # o que o numero diz
})

test_that("Minas: junta os dois tribunais, sem repetir, e o cadastro e' o do TRF6", {
  limpar_chave_do_datajud()
  distribuicao <- movimento_json("2015-01-01T10:00:00.000Z", 26, "Distribuicao")
  chamadas <- simular_indices(list(
    api_publica_trf6 = com_ocorrencias(ocorrencia("TRF6", "JE", c(
      distribuicao, movimento_json("2026-04-20T14:00:00.000Z", 11009, "Despacho")))),
    api_publica_trf1 = com_ocorrencias(ocorrencia("TRF1", "JE", c(
      distribuicao, movimento_json("2022-08-30T09:00:00.000Z", 123, "Remessa"))))
  ))
  resultado <- datajud_processo(NUMERO_DE_MINAS)
  expect_equal(chamadas$indices, c("api_publica_trf6", "api_publica_trf1", "api_publica_stj"))
  expect_equal(resultado$dados$tribunal, "TRF6")
  expect_equal(resultado$movimentos$descricao, c("Despacho", "Remessa", "Distribuicao"))
  expect_equal(resultado$movimentos$tribunal, c("TRF6", "TRF1", "TRF6"))  # o repetido fica com o 1o

  processo <- acompanhar(NUMERO_DE_MINAS, fontes = "datajud")
  expect_equal(processo$dados$tribunal, "TRF6")
  limpar_chave_do_datajud()
})

test_that("Minas: so' no TRF6, ou um dos dois fora do ar", {
  limpar_chave_do_datajud()
  so_no_trf6 <- com_ocorrencias(ocorrencia("TRF6", "JE", movimento_json("2026-01-01T10:00:00.000Z", 26, "Distribuicao")))
  simular_indices(list(api_publica_trf6 = so_no_trf6))
  expect_equal(nrow(datajud_processo(NUMERO_DE_MINAS, superior = FALSE)$movimentos), 1L)

  simular_indices(list(api_publica_trf6 = so_no_trf6,
                       api_publica_trf1 = resposta_json('{"erro":"indisponivel"}', status = 500)))
  expect_warning(resultado <- datajud_processo(NUMERO_DE_MINAS, superior = FALSE), "Nao consegui consultar o TRF1")
  expect_equal(resultado$dados$tribunal, "TRF6")

  fora_do_ar <- resposta_json('{"erro":"indisponivel"}', status = 500)
  simular_indices(list(api_publica_trf6 = fora_do_ar, api_publica_trf1 = fora_do_ar))
  expect_error(datajud_processo(NUMERO_DE_MINAS, superior = FALSE), "DataJud HTTP 500")
  limpar_chave_do_datajud()
})

test_that("o numero do TRF1 de fora de Minas continua indo so' ao TRF1", {
  limpar_chave_do_datajud()
  chamadas <- simular_indices(list())
  datajud_processo(NUMERO_DO_DF_NO_TRF1, superior = FALSE)
  expect_equal(chamadas$indices, "api_publica_trf1")
  processo <- acompanhar(NUMERO_DO_DF_NO_TRF1, fontes = "datajud")
  expect_equal(processo$dados$tribunal, "TRF1")
  limpar_chave_do_datajud()
})

test_that("movimentos com data, hora, ato_de e categoria; transito pelo 848", {
  limpar_chave_do_datajud()
  simular_indices(list(
    api_publica_tjpe = com_ocorrencias(ocorrencia("TJPE", "G1", c(
      movimento_json("2024-01-01T09:00:00.000Z", 26, "Distribuicao"),
      movimento_json("2024-03-01T15:30:00.000Z", 11009, "Mero expediente"),
      movimento_json("2024-06-01T00:00:00.000Z", 219, "Procedencia"),
      movimento_json("2024-08-01T12:00:00.000Z", 848, "Transito em julgado"),
      movimento_json("2024-08-02T12:00:00.000Z", 999999, "Codigo proprio do tribunal")
    ), ajuizamento = "2024-01-01T09:00:00.000Z")),
    api_publica_stj = com_ocorrencias(ocorrencia("STJ", "SUP", movimento_json("2025-02-01T10:00:00.000Z", 848, "Transito em julgado")))
  ))
  resultado <- datajud_processo("1234567-89.2024.8.17.0001")
  movimentos <- resultado$movimentos
  expect_equal(names(movimentos), c("data", "data_hora", "codigo", "descricao", "ato_de", "categoria", "grau", "tribunal"))
  expect_s3_class(movimentos$data, "Date")
  expect_s3_class(movimentos$data_hora, "POSIXct")
  expect_equal(movimentos$codigo, c("848", "999999", "848", "219", "11009", "26"))
  expect_equal(movimentos$ato_de, c("Serventu\u00e1rio", NA, "Serventu\u00e1rio", "Magistrado", "Magistrado", "Serventu\u00e1rio"))
  expect_equal(movimentos$categoria[4:6], c("Julgamento", "Despacho", "Distribuidor"))
  # O ultimo transito (o do STJ) e a data de ajuizamento em Date.
  expect_equal(resultado$dados$transito_em_julgado, as.Date("2025-02-01"))
  expect_equal(resultado$dados$data_ajuizamento, as.Date("2024-01-01"))
  limpar_chave_do_datajud()
})

test_that("processo que o DataJud nao tem: movimentos vazios, com as colunas", {
  limpar_chave_do_datajud()
  simular_indices(list())
  movimentos <- datajud_processo("1234567-89.2024.8.17.0001")$movimentos
  expect_equal(nrow(movimentos), 0L)
  expect_equal(names(movimentos), c("data", "data_hora", "codigo", "descricao", "ato_de", "categoria", "grau", "tribunal"))
  expect_s3_class(movimentos$data, "Date")
  expect_equal(nrow(subset(movimentos, ato_de == "Magistrado")), 0L)
})

test_that("sem transito, NA; a tabela da TPU tem versao", {
  limpar_chave_do_datajud()
  simular_indices(list(api_publica_tjpe = com_ocorrencias(ocorrencia("TJPE", "G1",
    movimento_json("2024-01-01T09:00:00.000Z", 26, "Distribuicao")))))
  dados <- datajud_processo("1234567-89.2024.8.17.0001", superior = FALSE)$dados
  expect_true(is.na(dados$transito_em_julgado))
  expect_s3_class(dados$transito_em_julgado, "Date")
  limpar_chave_do_datajud()

  tabela <- tpu_movimentos()
  expect_equal(attr(tabela, "versao"), "2026-11-05")
  expect_gt(nrow(tabela), 900)
  expect_false(anyDuplicated(tabela$codigo) > 0)
  expect_setequal(unique(tabela$ato_de), c("Magistrado", "Serventu\u00e1rio"))
  expect_equal(tabela$categoria[tabela$codigo == "11009"], "Despacho")
})

test_that("a linha do tempo: Date e POSIXct, categoria, e no mesmo dia o DataJud antes do DJEN", {
  limpar_chave_do_datajud()
  simular_indices(list(api_publica_tjpe = com_ocorrencias(ocorrencia("TJPE", "G1", c(
    movimento_json("2024-03-01T15:30:00.000Z", 11009, "Mero expediente"),
    movimento_json("2024-03-02T10:00:00.000Z", 60, "Expedicao de documento"))))))
  local_mocked_bindings(djen_comunicacoes = function(...) {
    tibble::tibble(data = as.Date(c("2024-03-02", "2024-03-05")), tipo = "Intimacao",
                   documento = NA_character_, orgao = "1a Vara")
  })
  linha_do_tempo <- acompanhar("1234567-89.2024.8.17.0001", fontes = c("datajud", "djen"))$movimentos
  expect_equal(names(linha_do_tempo), c("fonte", "data", "data_hora", "descricao", "categoria"))
  expect_equal(linha_do_tempo$fonte, c("djen", "datajud", "djen", "datajud"))
  expect_equal(format(linha_do_tempo$data), c("2024-03-05", "2024-03-02", "2024-03-02", "2024-03-01"))
  expect_equal(linha_do_tempo$categoria[c(2, 4)],
               c("Escriv\u00e3o/Diretor de Secretaria/Secret\u00e1rio Jur\u00eddico", "Despacho"))
  expect_true(all(is.na(linha_do_tempo$data_hora[linha_do_tempo$fonte == "djen"])))
  limpar_chave_do_datajud()
})
