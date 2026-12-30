# DJEN: pagina, total, o mesmo ato em varias linhas e o texto. Respostas INVENTADAS.

item_djen <- function(id, numero = "00000018920248170001", data = "2024-05-02", texto = "Intime-se.",
                      advogado = "FULANA DE TAL", oab = "1") {
  list(id = id, data_disponibilizacao = data, siglaTribunal = "TJPE", tipoComunicacao = "Intima\u00e7\u00e3o",
       numero_processo = numero, numeroprocessocommascara = NULL, tipoDocumento = "Despacho",
       nomeClasse = "PROCEDIMENTO COMUM", nomeOrgao = "1a Vara", texto = texto,
       link = paste0("https://exemplo.invalid/", id), hash = paste0("hash", id),
       destinatarioadvogados = list(list(advogado = list(nome = advogado, numero_oab = oab, uf_oab = "PE"))))
}

# Simula o DJEN: `paginas` e' uma lista com os itens de cada pagina; guarda os pedidos.
simular_djen <- function(paginas, total = NULL, env = parent.frame()) {
  pedidos <- new.env()
  pedidos$urls <- character()
  httr2::local_mocked_responses(function(req) {
    pedidos$urls <- c(pedidos$urls, req$url)
    pagina <- as.integer(sub("^.*[?&]pagina=([0-9]+).*$", "\\1", req$url))
    corpo <- list(items = if (pagina <= length(paginas)) paginas[[pagina]] else list())
    if (!is.null(total)) corpo$count <- total
    httr2::response_json(body = corpo)
  }, env = env)
  pedidos
}

test_that("itens vai de 5 a 1000; o padrao pede 1000 por pagina", {
  skip_if_not(exists("local_mocked_responses", envir = asNamespace("httr2")))
  expect_error(djen_comunicacoes(nome = "X", itens = 4), "de 5 a 1000")
  expect_error(djen_comunicacoes(nome = "X", itens = 1001), "de 5 a 1000")
  pedidos <- simular_djen(list(list(item_djen(1))), total = 1)
  djen_comunicacoes(nome = "X")
  expect_match(pedidos$urls, "itensPorPagina=1000", fixed = TRUE)
})

test_that("o total do DJEN nao para a busca: segue ate' a pagina incompleta", {
  skip_if_not(exists("local_mocked_responses", envir = asNamespace("httr2")))
  pagina_1 <- lapply(1:5, function(indice) item_djen(indice, texto = paste("Texto", indice)))
  pagina_2 <- lapply(6:10, function(indice) item_djen(indice, texto = paste("Texto", indice)))
  pagina_3 <- lapply(11:12, function(indice) item_djen(indice, texto = paste("Texto", indice)))

  # Busca sem termo (so' tribunal e data), como o DJEN em 30/12/2026: o "total" de
  # cada pagina e' o numero de itens dela.
  pedidos <- new.env()
  pedidos$urls <- character()
  paginas <- list(pagina_1, pagina_2, pagina_3)
  httr2::local_mocked_responses(function(req) {
    pedidos$urls <- c(pedidos$urls, req$url)
    pagina <- as.integer(sub("^.*[?&]pagina=([0-9]+).*$", "\\1", req$url))
    itens_da_pagina <- if (pagina <= length(paginas)) paginas[[pagina]] else list()
    httr2::response_json(body = list(items = itens_da_pagina, count = length(itens_da_pagina)))
  })
  resultado <- djen_comunicacoes(tribunal = "TJPE", data_inicio = "2024-05-02",
                                 data_fim = "2024-05-02", itens = 5)
  expect_equal(nrow(resultado), 12L)
  expect_length(pedidos$urls, 3L)
  expect_null(attr(resultado, "limite_paginas"))

  # Total multiplo do tamanho da pagina: um pedido a mais, que volta vazio.
  pedidos <- simular_djen(list(pagina_1, pagina_2), total = 10)
  resultado <- djen_comunicacoes(nome = "X", itens = 5)
  expect_equal(nrow(resultado), 10L)
  expect_length(pedidos$urls, 3L)
  expect_null(attr(resultado, "limite_paginas"))

  # Limite de paginas com a ultima cheia: marcado.
  simular_djen(list(pagina_1, pagina_2, pagina_3), total = 12)
  parcial <- djen_comunicacoes(nome = "X", itens = 5, max_paginas = 2)
  expect_equal(nrow(parcial), 10L)
  expect_equal(attr(parcial, "limite_paginas"), 2)
})

test_that("count 10000 quer dizer 10 mil ou mais: segue ate' a pagina incompleta", {
  skip_if_not(exists("local_mocked_responses", envir = asNamespace("httr2")))
  # Como o DJEN em 29/12/2026: count 10000 e 10.981 comunicacoes de verdade.
  pagina_cheia <- lapply(1:1000, item_djen)
  paginas <- c(rep(list(pagina_cheia), 10), list(pagina_cheia[1:981]))
  pedidos <- simular_djen(paginas, total = 10000)
  resultado <- djen_comunicacoes(nome = "X", juntar_mesmo_ato = FALSE)
  expect_equal(nrow(resultado), 10981L)
  expect_length(pedidos$urls, 11L)
  expect_null(attr(resultado, "falha"))

  # Recusa depois de 10 mil: a falha diz que e' o limite do DJEN.
  httr2::local_mocked_responses(function(req) {
    pagina <- as.integer(sub("^.*[?&]pagina=([0-9]+).*$", "\\1", req$url))
    if (pagina > 10) return(httr2::response(status_code = 500))
    httr2::response_json(body = list(items = pagina_cheia, count = 10000))
  })
  parcial <- djen_comunicacoes(nome = "X", juntar_mesmo_ato = FALSE, tentativas = 1)
  expect_equal(nrow(parcial), 10000L)
  expect_match(attr(parcial, "falha"), "HTTP 500 na pagina 11")
  expect_match(attr(parcial, "falha"), "divida o periodo")
})

test_that("o mesmo ato para varios destinatarios vira uma linha, com os advogados de todas", {
  skip_if_not(exists("local_mocked_responses", envir = asNamespace("httr2")))
  itens <- list(
    item_djen(1, texto = "Ato um.", advogado = "ADVOGADA A", oab = "1"),
    item_djen(2, texto = "Ato um.", advogado = "ADVOGADO B", oab = "2"),
    item_djen(3, texto = "Ato dois."),
    item_djen(4, texto = "Ato um.", advogado = "ADVOGADA A", oab = "1"),
    item_djen(5, texto = "Ato um.", data = "2024-05-03"),             # outro dia: outro ato
    item_djen(6, texto = "", numero = "00000028920248170001"),       # sem texto: nunca junta
    item_djen(7, texto = "", numero = "00000028920248170001")
  )
  simular_djen(list(itens), total = length(itens))
  juntas <- djen_comunicacoes(nome = "X")
  expect_equal(juntas$id, c("1", "3", "5", "6", "7"))
  expect_equal(juntas$copias, c(3L, 1L, 1L, 1L, 1L))
  expect_equal(juntas$advogados[1], "ADVOGADA A (OAB PE 1); ADVOGADO B (OAB PE 2)")
  expect_equal(juntas$hash[1], "hash1")

  simular_djen(list(itens), total = length(itens))
  separadas <- djen_comunicacoes(nome = "X", juntar_mesmo_ato = FALSE)
  expect_equal(nrow(separadas), 7L)
  expect_true(all(separadas$copias == 1L))
})

test_that("as colunas: data em Date, texto limpo, copias no fim", {
  skip_if_not(exists("local_mocked_responses", envir = asNamespace("httr2")))
  simular_djen(list(list(item_djen(1, texto = "<p>Decis&atilde;o\u200e</p><p>Cumpra-se.</p>"))), total = 1)
  resultado <- djen_comunicacoes(numero = "0000001-89.2024.8.17.0001")
  expect_equal(names(resultado), c("data", "tribunal", "numero", "tipo", "documento", "decisao", "classe",
                                   "orgao", "advogados", "texto", "link", "hash", "id", "copias"))
  expect_equal(resultado$data, as.Date("2024-05-02"))
  expect_equal(resultado$texto, "Decis\u00e3o\n\nCumpra-se.")
  expect_equal(resultado$numero, "0000001-89.2024.8.17.0001")
})
