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

test_that("buscar_por_partes afunila: so' os numeros comuns a todas as partes", {
  fake <- function(nome, ...) {
    nums <- if (nome == "A") c("1", "2", "3") else c("2", "3", "4")
    tibble::tibble(numero = nums, tribunal = "TJPE",
                   comunicacoes = rep(1L, length(nums)), ultima_data = "2024-01-01")
  }
  testthat::local_mocked_bindings(buscar_por_parte = fake)

  res <- buscar_por_partes(c("A", "B"))
  expect_s3_class(res, "tbl_df")
  expect_setequal(res$numero, c("2", "3"))        # so' os comuns (nao "1" nem "4")
  expect_equal(res$comunicacoes[res$numero == "2"], 2L)  # soma das duas partes

  expect_error(buscar_por_partes("A"), "pelo menos duas")
})
