# O que foi gravado pela versao 0.8.0 continua valendo: o estado do monitorar() e a
# pasta da varredura de buscar_por_parte(). Tudo inventado, nada vai para a rede.

linha_do_tempo_inventada <- function() {
  tibble::tibble(
    fonte = c("datajud", "datajud", "djen"),
    data = as.Date(c("2024-03-01", "2024-01-01", "2024-02-10")),
    data_hora = as.POSIXct(c("2024-03-01 15:30:00", "2024-01-01 09:00:00", NA), tz = "Etc/GMT+3"),
    descricao = c("Mero expediente", "Distribuicao", "[comunicacao] Intimacao - 1a Vara"),
    categoria = c("Despacho", "Distribuidor", NA)
  )
}

processo_inventado <- function(movimentos) {
  structure(list(numero = "1234567-89.2024.8.17.0001", dados = tibble::tibble(tribunal = "TJPE"),
                 movimentos = movimentos, comunicacoes = tibble::tibble(), fontes = "datajud", erros = list()),
            class = "rjud_processo")
}

test_that("monitorar: o estado da 0.8.0 nao faz os movimentos ja' vistos voltarem", {
  arquivo <- tempfile(fileext = ".rds")
  on.exit(unlink(arquivo), add = TRUE)
  # As chaves como a 0.8.0 gravava: a data como a fonte mandou.
  estado_antigo <- list(`12345678920248170001` = c(
    "datajud 2024-03-01T15:30:00.000Z Mero expediente",
    "datajud 2024-01-01T09:00:00.000Z Distribuicao",
    "djen 2024-02-10 [comunicacao] Intimacao - 1a Vara"))
  saveRDS(estado_antigo, arquivo)

  movimentos <- linha_do_tempo_inventada()
  local_mocked_bindings(acompanhar = function(numero, ...) processo_inventado(movimentos))
  expect_message(novidades <- monitorar("1234567-89.2024.8.17.0001", arquivo = arquivo, progresso = FALSE),
                 "Nenhuma novidade")
  expect_equal(nrow(novidades), 0L)
  expect_equal(attr(readRDS(arquivo), "versao_das_chaves"), 3L)

  # Um movimento novo aparece, com a categoria.
  movimentos <- rbind(tibble::tibble(fonte = "datajud", data = as.Date("2024-04-01"),
                                     data_hora = as.POSIXct("2024-04-01 11:00:00", tz = "Etc/GMT+3"),
                                     descricao = "Julgamento", categoria = "Julgamento"),
                      linha_do_tempo_inventada())
  novidades <- monitorar("1234567-89.2024.8.17.0001", arquivo = arquivo, progresso = FALSE)
  expect_equal(novidades$descricao, "Julgamento")
  expect_equal(names(novidades), c("numero", "fonte", "data", "data_hora", "descricao", "categoria"))
  expect_message(monitorar("1234567-89.2024.8.17.0001", arquivo = arquivo, progresso = FALSE), "Nenhuma novidade")
})

test_that("as chaves antigas viram as de agora, mesmo sem data ou sem descricao", {
  expect_equal(.chaves_de_agora(c("datajud 2024-03-01T15:30:00.000Z Mero expediente",
                                  "djen 2024-02-10 [comunicacao] Intimacao",
                                  "datajud NA Sem data",
                                  "datajud 2024-01-01T09:00:00.000Z ")),
               c("datajud 2024-03-01 15:30:00 Mero expediente",
                 "djen 2024-02-10 [comunicacao] Intimacao",
                 "datajud NA Sem data",
                 "datajud 2024-01-01 09:00:00 "))
  expect_equal(.chaves_de_agora(character(0)), character(0))
})

test_that("monitorar: o estado da 0.9.x com data de enfeite nao faz o movimento voltar", {
  arquivo <- tempfile(fileext = ".rds")
  on.exit(unlink(arquivo), add = TRUE)
  # Como a 0.9.x gravava (versao 2): 01/01/1900 ainda era data.
  estado_09 <- structure(list(`12345678920248170001` = c(
    "datajud 2024-03-01 15:30:00 Mero expediente",
    "datajud 1900-01-01 00:00:00 Distribuicao",
    "djen 2024-02-10 [comunicacao] Intimacao - 1a Vara")), versao_das_chaves = 2L)
  saveRDS(estado_09, arquivo)

  # A mesma linha do tempo, lida agora: a distribuicao sem data.
  movimentos <- linha_do_tempo_inventada()
  movimentos$data[2] <- NA
  movimentos$data_hora[2] <- NA
  local_mocked_bindings(acompanhar = function(numero, ...) processo_inventado(movimentos))
  expect_message(novidades <- monitorar("1234567-89.2024.8.17.0001", arquivo = arquivo, progresso = FALSE),
                 "Nenhuma novidade")
  expect_equal(nrow(novidades), 0L)
  expect_equal(attr(readRDS(arquivo), "versao_das_chaves"), 3L)
})

test_that("as chaves da 0.9.x perdem so' a data de enfeite", {
  expect_equal(.chaves_sem_enfeite(c("datajud 1900-01-01 00:00:00 Distribuicao",
                                     "datajud 1899-12-30 Arquivamento",
                                     "djen 1970-01-01 [comunicacao] X",
                                     "datajud 2024-03-01 15:30:00 Mero expediente 1900-01-01",
                                     "datajud NA Sem data")),
               c("datajud NA Distribuicao",
                 "datajud NA Arquivamento",
                 "djen NA [comunicacao] X",
                 "datajud 2024-03-01 15:30:00 Mero expediente 1900-01-01",
                 "datajud NA Sem data"))
})

test_that("varredura: a pasta da 0.8.0 (itens = 50, janela no formato antigo) continua valendo", {
  pasta <- file.path(tempdir(), "rjud_pasta_antiga")
  unlink(pasta, recursive = TRUE)
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)
  dir.create(pasta)
  # busca.rds como a 0.8.0 gravava, com itens e max_paginas.
  saveRDS(list(nome = "X", oab = NULL, advogado = NULL, uf_oab = NULL, tribunal = NULL,
               data_inicio = "2024-01-01", janela_dias = 1, itens = 50, max_paginas = 50,
               data_fim = "2024-01-02"), file.path(pasta, "busca.rds"))
  # Janela como a 0.8.0 gravava: data em texto, HTML no texto e o mesmo ato em duas linhas.
  janela_antiga <- tibble::tibble(
    data = c("2024-01-02", "2024-01-02", "2024-01-02"), tribunal = "TJPE",
    numero = c("0000001-89.2024.8.17.0001", "0000001-89.2024.8.17.0001", "0000002-89.2024.8.17.0001"),
    tipo = "Intimacao", documento = "Despacho", decisao = "Despacho", classe = "X", orgao = "Y",
    advogados = c("ADVOGADA A (OAB PE 1)", "ADVOGADO B (OAB PE 2)", NA),
    texto = c("<p>Ato um.</p>", "<p>Ato um.</p>", "Ato dois."),
    link = NA_character_, hash = c("h1", "h2", "h3"), id = c("1", "2", "3"))
  saveRDS(janela_antiga, file.path(pasta, "janela_2024-01-02_2024-01-02.rds"))

  lida <- .ler_janela_gravada(file.path(pasta, "janela_2024-01-02_2024-01-02.rds"))
  expect_equal(nrow(lida), 2L)
  expect_s3_class(lida$data, "Date")
  expect_equal(lida$texto, c("Ato um.", "Ato dois."))
  expect_equal(lida$copias, c(2L, 1L))

  pedidas <- character(0)
  local_mocked_bindings(djen_comunicacoes = function(data_inicio = NULL, data_fim = NULL, ...) {
    pedidas <<- c(pedidas, paste(data_inicio, data_fim, sep = ".."))
    tibble::tibble(data = as.Date(data_inicio), tribunal = "TJPE", numero = "0000003-89.2024.8.17.0001",
                   texto = "Ato tres.", copias = 1L)
  })
  achados <- buscar_por_parte(nome = "X", data_inicio = "2024-01-01", janela_dias = 1, pausa = 0,
                              progresso = FALSE, pasta = pasta)
  expect_equal(pedidas, "2024-01-01..2024-01-01")  # so' a que faltava
  expect_equal(sort(achados$numero), c("0000001-89.2024.8.17.0001", "0000002-89.2024.8.17.0001",
                                       "0000003-89.2024.8.17.0001"))
  expect_equal(achados$comunicacoes[achados$numero == "0000001-89.2024.8.17.0001"], 1L)  # um ato
  expect_s3_class(achados$ultima_data, "Date")
})

test_that("acompanhar_lote: transito, aguardando e ultimo movimento em Date", {
  local_mocked_bindings(acompanhar = function(numero, ...) {
    processo <- processo_inventado(linha_do_tempo_inventada())
    processo$dados$transito_em_julgado <- as.Date("2024-05-01")
    processo
  })
  resumo <- acompanhar_lote("1234567-89.2024.8.17.0001", pausa = 0, progresso = FALSE)
  expect_equal(resumo$transito_em_julgado, as.Date("2024-05-01"))
  expect_s3_class(resumo$aguardando_desde, "Date")
  expect_equal(resumo$ultimo_mov_data, as.Date("2024-03-01"))
})
