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
