test_that("a chave publica do DataJud e' uma string nao vazia", {
  k <- datajud_apikey_publica()
  expect_type(k, "character")
  expect_true(nzchar(k))
})

test_that("datajud_apikey respeita a variavel de ambiente", {
  limpar_chave_do_datajud()
  withr::local_envvar(DATAJUD_APIKEY = NA)
  expect_equal(datajud_apikey(), datajud_apikey_publica())  # cai no padrao
  Sys.setenv(DATAJUD_APIKEY = "chave_de_teste")
  expect_equal(datajud_apikey(), "chave_de_teste")           # a env vence
})
