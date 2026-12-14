# DJEN simulado: cada janela devolve uma comunicacao de um processo proprio
# (numero pelo dia de inicio). As janelas em `janelas_que_falham` falham do
# jeito pedido, e `chamadas` conta quantas vezes cada janela foi pedida.
djen_simulado <- function(janelas_que_falham = character(0), modo_falha = "erro") {
  chamadas <- new.env()
  chamadas$janelas <- character(0)
  djen_falso <- function(data_inicio = NULL, data_fim = NULL, ...) {
    janela <- paste(data_inicio, data_fim, sep = "..")
    chamadas$janelas <- c(chamadas$janelas, janela)
    if (janela %in% janelas_que_falham) {
      if (modo_falha == "erro") stop("conexao caiu")
      return(structure(tibble::tibble(), falha = "DJEN HTTP 500 na pagina 1"))
    }
    dia <- substr(data_inicio, 9, 10)
    tibble::tibble(data = data_inicio, tribunal = "TJPE",
                   numero = sprintf("00000%s-89.2024.8.17.0001", dia))
  }
  list(djen = djen_falso, chamadas = chamadas)
}

test_that("janela que falha vira aviso e atributo, nao '0 comunicacoes'", {
  simulado <- djen_simulado(janelas_que_falham = "2024-01-02..2024-01-02")
  testthat::local_mocked_bindings(djen_comunicacoes = simulado$djen)

  expect_warning(
    achados <- buscar_por_parte(nome = "X", data_inicio = "2024-01-01", data_fim = "2024-01-03",
                                janela_dias = 1, pausa = 0, progresso = FALSE),
    "INCOMPLETO")
  expect_equal(nrow(achados), 2L)
  expect_match(attr(achados, "janelas_com_falha"), "2024-01-02..2024-01-02")
})

test_that("HTTP recusado no DJEN (atributo falha) tambem conta como janela que falhou", {
  simulado <- djen_simulado(janelas_que_falham = "2024-01-01..2024-01-01", modo_falha = "http")
  testthat::local_mocked_bindings(djen_comunicacoes = simulado$djen)

  expect_warning(
    achados <- buscar_por_parte(nome = "X", data_inicio = "2024-01-01", data_fim = "2024-01-02",
                                janela_dias = 1, pausa = 0, progresso = FALSE),
    "HTTP 500")
  expect_equal(nrow(achados), 1L)
})

test_that("com pasta, a segunda rodada busca so' a janela que faltou", {
  pasta <- file.path(tempdir(), "rjud_retomada_teste")
  unlink(pasta, recursive = TRUE)
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)

  primeira <- djen_simulado(janelas_que_falham = "2024-01-02..2024-01-02")
  testthat::local_mocked_bindings(djen_comunicacoes = primeira$djen)
  expect_warning(
    buscar_por_parte(nome = "X", data_inicio = "2024-01-01", data_fim = "2024-01-03",
                     janela_dias = 1, pausa = 0, progresso = FALSE, pasta = pasta),
    "mesma `pasta`")
  expect_length(primeira$chamadas$janelas, 3L)

  segunda <- djen_simulado()
  testthat::local_mocked_bindings(djen_comunicacoes = segunda$djen)
  completo <- buscar_por_parte(nome = "X", data_inicio = "2024-01-01", data_fim = "2024-01-03",
                               janela_dias = 1, pausa = 0, progresso = FALSE, pasta = pasta)
  expect_equal(segunda$chamadas$janelas, "2024-01-02..2024-01-02")
  expect_equal(nrow(completo), 3L)
  expect_null(attr(completo, "janelas_com_falha"))

  # sem data_fim, a retomada usa o fim gravado (e nao pede nada: tudo gravado)
  terceira <- djen_simulado()
  testthat::local_mocked_bindings(djen_comunicacoes = terceira$djen)
  de_novo <- buscar_por_parte(nome = "X", data_inicio = "2024-01-01",
                              janela_dias = 1, pausa = 0, progresso = FALSE, pasta = pasta)
  expect_length(terceira$chamadas$janelas, 0L)
  expect_equal(de_novo, completo)
})

test_that("pasta de outra busca e' recusada; arquivo de janela estragado e' buscado de novo", {
  pasta <- file.path(tempdir(), "rjud_retomada_outra")
  unlink(pasta, recursive = TRUE)
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)

  simulado <- djen_simulado()
  testthat::local_mocked_bindings(djen_comunicacoes = simulado$djen)
  buscar_por_parte(nome = "X", data_inicio = "2024-01-01", data_fim = "2024-01-02",
                   janela_dias = 1, pausa = 0, progresso = FALSE, pasta = pasta)

  expect_error(
    buscar_por_parte(nome = "OUTRA", data_inicio = "2024-01-01", data_fim = "2024-01-02",
                     janela_dias = 1, pausa = 0, progresso = FALSE, pasta = pasta),
    "outra busca \\(difere em: nome\\)")
  expect_error(
    buscar_por_parte(nome = "X", data_inicio = "2024-01-01", data_fim = "2024-01-05",
                     janela_dias = 1, pausa = 0, progresso = FALSE, pasta = pasta),
    "difere em: data_fim")
  # 30 e 30L, itens omitido e itens = 50: a mesma busca
  expect_silent(
    buscar_por_parte(nome = "X", data_inicio = "2024-01-01", data_fim = "2024-01-02",
                     janela_dias = 1L, pausa = 0, progresso = FALSE, pasta = pasta, itens = 50))

  writeLines("lixo", file.path(pasta, "janela_2024-01-01_2024-01-01.rds"))
  outro <- djen_simulado()
  testthat::local_mocked_bindings(djen_comunicacoes = outro$djen)
  refeito <- buscar_por_parte(nome = "X", data_inicio = "2024-01-01", data_fim = "2024-01-02",
                              janela_dias = 1, pausa = 0, progresso = FALSE, pasta = pasta)
  expect_equal(outro$chamadas$janelas, "2024-01-01..2024-01-01")
  expect_equal(nrow(refeito), 2L)
})

test_that("buscar_por_partes grava cada criterio na sua subpasta", {
  pasta <- file.path(tempdir(), "rjud_retomada_partes")
  unlink(pasta, recursive = TRUE)
  on.exit(unlink(pasta, recursive = TRUE), add = TRUE)

  simulado <- djen_simulado()
  testthat::local_mocked_bindings(djen_comunicacoes = simulado$djen)
  buscar_por_partes(nomes = "EMPRESA A", advogados = "FULANO", data_inicio = "2024-01-01",
                    data_fim = "2024-01-01", janela_dias = 1, pausa = 0, progresso = FALSE,
                    pasta = pasta)
  expect_setequal(list.files(pasta), c("parte_EMPRESA A", "advogado_FULANO"))
})

test_that("janela que para no limite de paginas gera aviso proprio", {
  djen_no_limite <- function(data_inicio = NULL, ...) {
    structure(tibble::tibble(data = data_inicio, tribunal = "TJPE",
                             numero = "0000001-89.2024.8.17.0001"),
              limite_paginas = 50)
  }
  testthat::local_mocked_bindings(djen_comunicacoes = djen_no_limite)
  expect_warning(
    achados <- buscar_por_parte(nome = "X", data_inicio = "2024-01-01", data_fim = "2024-01-01",
                                janela_dias = 1, pausa = 0, progresso = FALSE),
    "limite de paginas")
  expect_equal(attr(achados, "janelas_no_limite"), "2024-01-01..2024-01-01")
  expect_null(attr(achados, "janelas_com_falha"))
})

test_that("djen_comunicacoes marca o limite quando a ultima pagina vem cheia", {
  skip_if_not(exists("local_mocked_responses", envir = asNamespace("httr2")))
  pagina_cheia <- list(items = list(list(numero_processo = "00000018920248170001"),
                                    list(numero_processo = "00000028920248170001")))
  httr2::local_mocked_responses(function(req) httr2::response_json(body = pagina_cheia))
  resultado <- djen_comunicacoes(nome = "X", itens = 2, max_paginas = 1)
  expect_equal(nrow(resultado), 2L)
  expect_equal(attr(resultado, "limite_paginas"), 1)
  expect_null(attr(resultado, "falha"))
})

test_that("djen_comunicacoes marca a falha quando o DJEN recusa", {
  skip_if_not(exists("local_mocked_responses", envir = asNamespace("httr2")))
  httr2::local_mocked_responses(function(req) httr2::response(status_code = 500))
  expect_warning(resultado <- djen_comunicacoes(nome = "X", tentativas = 1), "HTTP 500")
  expect_equal(nrow(resultado), 0L)
  expect_equal(attr(resultado, "falha"), "DJEN HTTP 500 na pagina 1")
})
