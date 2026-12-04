test_that("acompanhar_lote: detalhado=TRUE devolve os objetos; FALSE, o resumo", {
  fake <- function(numero, ...) {
    structure(list(
      numero = numero,
      dados = tibble::tibble(tribunal = "TJPE", classe = "Procedimento"),
      movimentos = tibble::tibble(fonte = "datajud", data = "2024-01-01", descricao = "Distribuido"),
      comunicacoes = tibble::tibble(),
      fontes = "datajud", erros = list()
    ), class = "rjud_processo")
  }
  testthat::local_mocked_bindings(acompanhar = fake)

  objs <- acompanhar_lote("1234567-89.2024.8.17.0001", pausa = 0, detalhado = TRUE)
  expect_type(objs, "list")
  expect_s3_class(objs[[1]], "rjud_processo")
  expect_equal(nrow(objs[[1]]$movimentos), 1L)

  tab <- acompanhar_lote("1234567-89.2024.8.17.0001", pausa = 0)
  expect_s3_class(tab, "tbl_df")
  expect_equal(tab$n_movimentos, 1L)
  expect_s3_class(attr(tab, "detalhes")[[1]], "rjud_processo")
})

test_that("buscar_por_partes: todas=TRUE afunila (intersecao); FALSE junta (uniao)", {
  fake <- function(nome = NULL, advogado = NULL, ...) {
    chave <- if (!is.null(nome)) nome else advogado
    nums <- switch(chave, "A" = c("1", "2", "3"), "B" = c("2", "3", "4"),
                   "ADV" = c("3", "4", "5"), character(0))
    tibble::tibble(numero = nums, tribunal = "TJPE",
                   comunicacoes = rep(1L, length(nums)), ultima_data = "2024-01-01")
  }
  testthat::local_mocked_bindings(buscar_por_parte = fake)

  afunila <- buscar_por_partes(c("A", "B"))                 # padrao: todas = TRUE
  expect_s3_class(afunila, "tbl_df")
  expect_setequal(afunila$numero, c("2", "3"))              # so' os comuns
  expect_equal(afunila$comunicacoes[afunila$numero == "2"], 2L)  # soma das duas partes

  junta <- buscar_por_partes(c("A", "B"), todas = FALSE)    # uniao
  expect_setequal(junta$numero, c("1", "2", "3", "4"))      # qualquer uma

  # mistura parte + advogado: intersecao de A (1,2,3) com ADV (3,4,5) = 3
  parte_mais_adv <- buscar_por_partes(nomes = "A", advogados = "ADV")
  expect_setequal(parte_mais_adv$numero, "3")

  expect_error(buscar_por_partes("A"), "pelo menos dois")
})
