# Resultado do julgamento pelos movimentos. Movimentos INVENTADOS, nada vai para a rede.

movimento <- function(codigo, data, grau = "G1", descricao = NA_character_, hora = "12:00:00", tribunal = "TJPE") {
  tibble::tibble(data = as.Date(data), data_hora = as.POSIXct(paste(data, hora), tz = "Etc/GMT+3"),
                 codigo = codigo, descricao = descricao, grau = grau, tribunal = tribunal)
}

test_that("cada codigo tem o resultado dele ou o do mais proximo acima na arvore", {
  expect_equal(.resultado_dos_codigos(c("219", "220", "221", "466", "442", "447", "463", "218", "230", "12434",
                                        "1048", "202", "26", "193", "385", NA, "99999999")),
               c("Procedente", "Improcedente", "Procedente em parte", "Acordo", "Concedido", "Denegado",
                 "Sem resolu\u00e7\u00e3o do m\u00e9rito", "Sem resolu\u00e7\u00e3o do m\u00e9rito", "Prejudicado",
                 "Provido", "Extin\u00e7\u00e3o da punibilidade", NA, NA, NA, NA, NA, NA))
})

test_that("todo codigo da lista existe na TPU e fica no ramo Julgamento", {
  codigos <- c(unlist(.CODIGOS_DO_RESULTADO, use.names = FALSE), .JULGAMENTOS_SEM_RESULTADO_PROPRIO)
  expect_true(all(codigos %in% .TPU_MOVIMENTOS$codigo))
  expect_true(all(.categorias_dos_codigos(codigos)$categoria == "Julgamento"))
})

test_that("uma linha por instancia; vale o primeiro julgamento, os outros vao para demais_resultados", {
  movimentos <- rbind(
    movimento("26", "2024-01-10", descricao = "Distribui\u00e7\u00e3o"),
    movimento("200", "2024-07-01", descricao = "N\u00e3o-Acolhimento de Embargos de Declara\u00e7\u00e3o"),
    movimento("220", "2024-06-03", descricao = "Improced\u00eancia"),
    movimento("239", "2025-02-20", grau = "G2", descricao = "N\u00e3o-Provimento"),
    movimento("26", "2024-09-01", grau = "G2", descricao = "Distribui\u00e7\u00e3o"),
    movimento("848", "2025-04-01", grau = "G2")
  )
  resultado <- resultado_julgamento(movimentos[order(movimentos$data, decreasing = TRUE), ])
  expect_equal(names(resultado), c("tribunal", "grau", "resultado", "codigo", "descricao", "data", "data_hora",
                                   "demais_resultados"))
  expect_equal(resultado$grau, c("G1", "G2"))
  expect_equal(resultado$resultado, c("Improcedente", "N\u00e3o provido"))
  expect_equal(resultado$data, as.Date(c("2024-06-03", "2025-02-20")))
  expect_s3_class(resultado$data_hora, "POSIXct")
  expect_equal(resultado$demais_resultados,
               c("2024-07-01 N\u00e3o-Acolhimento de Embargos de Declara\u00e7\u00e3o (200)", NA))
})

test_that("embargos antes do julgamento nao viram o resultado; o mesmo dia desempata pelo codigo", {
  movimentos <- rbind(movimento("198", "2024-05-01"), movimento("221", "2024-06-03"),
                      movimento("219", "2024-06-03"))
  resultado <- resultado_julgamento(movimentos)
  expect_equal(resultado$resultado, "Procedente")
  expect_equal(resultado$codigo, "219")
  expect_equal(resultado$descricao, "Proced\u00eancia")  # sem descricao, o nome da TPU
  expect_match(resultado$demais_resultados, "^2024-05-01 .* \\(198\\); 2024-06-03 .* \\(221\\)$")
})

test_that("o movimento sem hora conta pelo dia, e o sem data vai para o fim", {
  movimentos <- rbind(movimento("220", "2024-06-03"), movimento("219", "2024-05-01"))
  movimentos$data_hora[2] <- NA
  expect_equal(resultado_julgamento(movimentos)$codigo, "219")
  movimentos$data[2] <- NA
  expect_equal(resultado_julgamento(movimentos)$codigo, "220")
  expect_match(resultado_julgamento(movimentos)$demais_resultados, "^sem data ")
})

test_that("sem julgamento, ou so' com o que nao tem categoria: resultado NA", {
  sem_julgamento <- resultado_julgamento(movimento("26", "2024-01-10"))
  expect_equal(nrow(sem_julgamento), 1L)
  expect_true(is.na(sem_julgamento$resultado) && is.na(sem_julgamento$codigo) && is.na(sem_julgamento$data))
  expect_s3_class(sem_julgamento$data, "Date")

  falencia <- resultado_julgamento(movimento("202", "2024-01-10", descricao = "Decreta\u00e7\u00e3o de fal\u00eancia"))
  expect_true(is.na(falencia$resultado))
  expect_equal(falencia$codigo, "202")
})

test_that("aceita o resultado de datajud_processo(), o numero e tabela sem grau; recusa o acompanhar()", {
  movimentos <- rbind(movimento("26", "2024-01-10"), movimento("466", "2024-03-01"))
  expect_equal(resultado_julgamento(list(dados = tibble::tibble(), movimentos = movimentos))$resultado, "Acordo")

  local_mocked_bindings(datajud_processo = function(numero, ...) list(dados = tibble::tibble(), movimentos = movimentos))
  expect_equal(resultado_julgamento("1234567-89.2024.8.17.0001")$resultado, "Acordo")

  so_codigo <- data.frame(codigo = c("26", "220"))
  resultado <- resultado_julgamento(so_codigo)
  expect_equal(resultado$resultado, "Improcedente")
  expect_true(is.na(resultado$grau))

  expect_error(resultado_julgamento(structure(list(), class = "rjud_processo")), "acompanhar")
  expect_error(resultado_julgamento(data.frame(x = 1)), "codigo")
})

test_that("sem movimento: tabela vazia com as colunas", {
  vazio <- resultado_julgamento(.movimentos_vazios())
  expect_equal(nrow(vazio), 0L)
  expect_equal(names(vazio), names(.resultados_vazios()))
  expect_s3_class(vazio$data, "Date")
})
