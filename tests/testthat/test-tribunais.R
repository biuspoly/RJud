test_that("sigla_por_numero reconhece os segmentos CNJ", {
  expect_equal(sigla_por_numero("1234567-89.2024.8.17.0001"), "TJPE")  # Estadual
  expect_equal(sigla_por_numero("0000000-00.2024.4.05.0000"), "TRF5")  # Federal
  expect_equal(sigla_por_numero("0000000-00.2024.5.06.0000"), "TRT6")  # Trabalho
  expect_equal(sigla_por_numero("0000000-00.2024.6.17.0000"), "TRE-PE")  # Eleitoral
  expect_null(sigla_por_numero("123"))                                 # numero invalido
})

test_that(".formatar_cnj formata 20 digitos e devolve o resto intacto", {
  expect_equal(RJud:::.formatar_cnj("12345678920248170001"), "1234567-89.2024.8.17.0001")
  expect_equal(RJud:::.formatar_cnj("abc"), "abc")
})

test_that(".so_digitos tira tudo que nao e' digito", {
  expect_equal(RJud:::.so_digitos("1234567-89.2024.8.17.0001"), "12345678920248170001")
  expect_equal(RJud:::.so_digitos(NULL), "")
})

test_that(".datajud_alias monta o alias da API publica", {
  expect_equal(RJud:::.datajud_alias("1234567-89.2024.8.17.0001"), "api_publica_tjpe")
  expect_null(RJud:::.datajud_alias("123"))
})
