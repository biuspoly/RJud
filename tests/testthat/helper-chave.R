# Esquece a chave da sessao e a guardada, para cada teste comecar do zero.
limpar_chave_do_datajud <- function() {
  rm(list = ls(.rjud_estado, all.names = TRUE), envir = .rjud_estado)
  unlink(.arquivo_da_chave())
}

# Chaves INVENTADAS no formato da real (base64 de "usuario:segredo").
chave_inventada <- function(texto) jsonlite::base64_enc(charToRaw(texto))

# Trecho no desenho da pagina da wiki do CNJ: o exemplo "[Chave Publica]" antes e
# a chave vigente depois de "APIKey atual".
pagina_da_wiki <- function(chave) {
  paste0(
    "<article><p>Para incorporar a API Key em suas requisicoes, utilize o formato ",
    "&quot;Authorization: APIKey <!-- -->[Chave Publica]<!-- -->&quot; no cabecalho.</p>",
    "<ul><li><strong>APIKey atual</strong>:<ul><li>Authorization: APIKey <strong>", chave,
    "</strong></li></ul></li></ul></article>"
  )
}

resposta_json <- function(corpo, status = 200) {
  httr2::response(status_code = status, headers = list(`Content-Type` = "application/json"),
                  body = charToRaw(enc2utf8(corpo)))
}

resposta_sem_ocorrencias <- function() resposta_json('{"hits":{"hits":[]}}')

com_ocorrencias <- function(...) resposta_json(paste0('{"hits":{"hits":[', paste(c(...), collapse = ","), ']}}'))

resposta_do_datajud <- function(status) {
  corpo <- if (status == 200) {
    paste0('{"hits":{"hits":[{"_source":{"tribunal":"TJPE","classe":{"nome":"Procedimento Comum"},',
           '"grau":"G1","movimentos":[{"dataHora":"2024-01-01T00:00:00","codigo":26,"nome":"Distribuicao"}]}}]}}')
  } else {
    '{"message":"unauthorized"}'
  }
  httr2::response(status_code = status, headers = list(`Content-Type` = "application/json"),
                  body = charToRaw(corpo))
}
