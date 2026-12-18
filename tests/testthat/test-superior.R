NUMERO_TJPE <- "1234567-89.2024.8.17.0001"

ocorrencia_tjpe <- function(codigo_municipio = 2611606) {
  paste0('{"_source":{"tribunal":"TJPE","grau":"G1","classe":{"codigo":7,"nome":"Procedimento Comum"},',
         '"orgaoJulgador":{"codigo":1,"nome":"1a Vara Civel","codigoMunicipioIBGE":', codigo_municipio, '},',
         '"sistema":{"codigo":1,"nome":"PJe"},"formato":{"codigo":1,"nome":"Eletronico"},"nivelSigilo":0,',
         '"dataAjuizamento":"20240101000000",',
         '"movimentos":[{"dataHora":"2024-01-01T00:00:00","codigo":26,"nome":"Distribuicao"},',
         '{"dataHora":"2024-06-01T00:00:00","codigo":22,"nome":"Sentenca"}]}}')
}

OCORRENCIA_STJ <- paste0(
  '{"_source":{"tribunal":"STJ","grau":"SUP","classe":{"codigo":1032,"nome":"Recurso Especial"},',
  '"orgaoJulgador":{"codigo":2,"nome":"Vice-Presidencia","codigoMunicipioIBGE":5300108},',
  '"sistema":{"codigo":-1,"nome":"Invalido"},"formato":{"codigo":1,"nome":"Eletronico"},"nivelSigilo":0,',
  '"movimentos":[{"dataHora":"2025-03-01T00:00:00","codigo":51,"nome":"Conclusao"}]}}'
)

com_ocorrencias <- function(...) resposta_json(paste0('{"hits":{"hits":[', paste(c(...), collapse = ","), ']}}'))

# Simula o DataJud (TJPE e STJ) e o IBGE, guardando os enderecos consultados.
simular_datajud <- function(resposta_tjpe = com_ocorrencias(ocorrencia_tjpe()),
                            resposta_stj = com_ocorrencias(OCORRENCIA_STJ),
                            ibge_falha = FALSE, env = parent.frame()) {
  chamadas <- new.env()
  chamadas$urls <- character()
  chamadas$ibge <- character()
  local_mocked_bindings(
    .datajud_pedir = function(url, corpo_requisicao, apikey, tentativas) {
      chamadas$urls <- c(chamadas$urls, url)
      if (grepl("api_publica_stj", url, fixed = TRUE)) resposta_stj else resposta_tjpe
    },
    .baixar_municipio_ibge = function(codigo) {
      chamadas$ibge <- c(chamadas$ibge, codigo)
      if (ibge_falha) stop("sem rede", call. = FALSE)
      list(nome = "Recife", uf = "PE")
    },
    .env = env
  )
  chamadas
}

test_that("o superior de cada segmento: STJ, TST ou TSE", {
  expect_equal(.datajud_alias_superior("1234567-89.2024.8.17.0001"), "api_publica_stj")  # Estadual
  expect_equal(.datajud_alias_superior("0000000-00.2024.4.05.0000"), "api_publica_stj")  # Federal
  expect_equal(.datajud_alias_superior("0000000-00.2024.5.06.0000"), "api_publica_tst")  # Trabalho
  expect_equal(.datajud_alias_superior("0000000-00.2024.6.17.0000"), "api_publica_tse")  # Eleitoral
  expect_null(.datajud_alias_superior("0000000-00.2024.3.00.0000"))                      # ja' e' o STJ
  expect_null(.datajud_alias_superior("123"))
})

test_that("o recurso no STJ entra nos dados e nos movimentos", {
  limpar_chave_do_datajud()
  chamadas <- simular_datajud()
  resultado <- datajud_processo(NUMERO_TJPE)

  expect_equal(chamadas$urls, c(
    "https://api-publica.datajud.cnj.jus.br/api_publica_tjpe/_search",
    "https://api-publica.datajud.cnj.jus.br/api_publica_stj/_search"
  ))
  dados <- resultado$dados
  expect_equal(dados$tribunal, "TJPE")
  expect_equal(dados$classe, "Procedimento Comum")
  expect_equal(dados$grau, "G1, SUP")
  expect_equal(dados$tribunal_superior, "STJ")
  expect_equal(dados$classe_superior, "Recurso Especial")

  movimentos <- resultado$movimentos
  expect_equal(movimentos$descricao, c("Conclusao", "Sentenca", "Distribuicao"))  # mais recente primeiro
  expect_equal(movimentos$grau, c("SUP", "G1", "G1"))
  expect_equal(movimentos$tribunal, c("STJ", "TJPE", "TJPE"))
  limpar_chave_do_datajud()
})

test_that("superior = FALSE nao consulta o STJ", {
  limpar_chave_do_datajud()
  chamadas <- simular_datajud()
  resultado <- datajud_processo(NUMERO_TJPE, superior = FALSE)
  expect_equal(length(chamadas$urls), 1)
  expect_true(is.na(resultado$dados$tribunal_superior))
  expect_equal(resultado$dados$grau, "G1")
  limpar_chave_do_datajud()
})

test_that("STJ fora do ar: aviso, e o processo do TJPE vem inteiro", {
  limpar_chave_do_datajud()
  simular_datajud(resposta_stj = resposta_json('{"erro":"indisponivel"}', status = 500))
  expect_warning(resultado <- datajud_processo(NUMERO_TJPE), "Nao consegui consultar o STJ")
  expect_equal(resultado$dados$classe, "Procedimento Comum")
  expect_equal(nrow(resultado$movimentos), 2)
  expect_true(is.na(resultado$dados$classe_superior))
  limpar_chave_do_datajud()
})

test_that("sistema, formato, sigilo e o municipio pelo IBGE", {
  limpar_chave_do_datajud()
  chamadas <- simular_datajud()
  dados <- datajud_processo(NUMERO_TJPE)$dados
  expect_equal(dados$sistema, "PJe")
  expect_equal(dados$formato, "Eletronico")
  expect_identical(dados$nivel_sigilo, 0L)
  expect_equal(c(dados$municipio, dados$uf), c("Recife", "PE"))

  # O municipio e' o do tribunal de origem, e o IBGE e' consultado uma vez por sessao.
  datajud_processo(NUMERO_TJPE)
  expect_equal(chamadas$ibge, "2611606")
  limpar_chave_do_datajud()
})

test_that("codigo que nao e' de municipio nem vai ao IBGE; IBGE fora do ar deixa NA", {
  limpar_chave_do_datajud()
  chamadas <- simular_datajud(resposta_tjpe = com_ocorrencias(ocorrencia_tjpe(codigo_municipio = 743)),
                              resposta_stj = com_ocorrencias())
  dados <- datajud_processo(NUMERO_TJPE)$dados
  expect_true(is.na(dados$municipio))
  expect_equal(length(chamadas$ibge), 0)
  # No acompanhar() as colunas vazias continuam la', com NA (e nao somem).
  dados_do_acompanhar <- acompanhar(NUMERO_TJPE, fontes = "datajud")$dados
  expect_true(all(c("municipio", "uf", "tribunal_superior", "classe_superior") %in% names(dados_do_acompanhar)))
  expect_true(is.na(dados_do_acompanhar$tribunal_superior))
  limpar_chave_do_datajud()

  chamadas <- simular_datajud(ibge_falha = TRUE)
  expect_true(is.na(datajud_processo(NUMERO_TJPE)$dados$uf))
  datajud_processo(NUMERO_TJPE)
  expect_equal(length(chamadas$ibge), 2)  # a falha nao fica guardada
  limpar_chave_do_datajud()
})

test_that("nome de tabela: o 'Invalido' dos superiores vira NA", {
  expect_equal(.nome_da_tabela(list(codigo = 1L, nome = "PJe")), "PJe")
  expect_true(is.na(.nome_da_tabela(list(codigo = -1L, nome = "Invalido"))))
  expect_true(is.na(.nome_da_tabela(NULL)))
})

test_that("acompanhar marca o recurso com a sigla e nao muda os outros movimentos", {
  limpar_chave_do_datajud()
  simular_datajud()
  processo <- acompanhar(NUMERO_TJPE, fontes = "datajud")
  expect_equal(processo$movimentos$descricao, c("[STJ] Conclusao", "Sentenca", "Distribuicao"))
  expect_equal(processo$dados$tribunal_superior, "STJ")
  expect_output(print(processo), "Recurso: STJ - Recurso Especial")
  limpar_chave_do_datajud()
})
