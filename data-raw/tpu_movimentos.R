# Monta a tabela interna de movimentos (R/sysdata.rda) a partir da Tabela Processual
# Unificada (TPU) do CNJ: o arquivo "Dados - Mysql" da tabela de movimentos, em
# https://www.cnj.jus.br/sgt/versoes.php?tipo_tabela=M . Rodar da pasta do pacote:
#
#   Rscript data-raw/tpu_movimentos.R
#
# Quando o CNJ publicar versao nova, trocar ARQUIVO_DA_VERSAO e VERSAO_DA_TPU (estao na
# pagina acima: o numero antes de "_dump_dados.sql" e a data da versao) e rodar de novo.

ARQUIVO_DA_VERSAO <- "85_dump_dados.sql"
VERSAO_DA_TPU <- "2026-11-05"
URL_DO_ARQUIVO <- paste0("https://www.cnj.jus.br/sgt/enviarArquivo.php?url=", ARQUIVO_DA_VERSAO,
                         "&nome=dump_dados.sql")

arquivo_baixado <- tempfile(fileext = ".sql")
utils::download.file(URL_DO_ARQUIVO, arquivo_baixado, mode = "wb", quiet = TRUE)

# O arquivo vem em windows-1252. Cada item e' um INSERT numa linha so'; os movimentos
# tem tipo_item = 'M' (os outros tipos sao classes, assuntos e documentos).
linhas <- readLines(arquivo_baixado, encoding = "latin1", warn = FALSE)
linhas <- iconv(linhas, from = "CP1252", to = "UTF-8")
linhas <- linhas[startsWith(linhas, "INSERT INTO sgt_consulta.itens")]

colunas_do_insert <- function(linha) {
  nomes <- sub("^INSERT INTO sgt_consulta\\.itens \\(([^)]*)\\).*$", "\\1", linha)
  trimws(strsplit(nomes, ",", fixed = TRUE)[[1]])
}

valores_do_insert <- function(linha) {
  dentro <- sub("^.*\\) VALUES \\((.*)\\);\\s*$", "\\1", linha)
  pedacos <- regmatches(dentro, gregexpr("'(?:[^'\\\\]|\\\\.|'')*'|NULL|[^,]+", dentro, perl = TRUE))[[1]]
  pedacos <- trimws(pedacos)
  pedacos[pedacos == "NULL"] <- NA_character_
  entre_aspas <- !is.na(pedacos) & startsWith(pedacos, "'")
  pedacos[entre_aspas] <- substr(pedacos[entre_aspas], 2, nchar(pedacos[entre_aspas]) - 1)
  pedacos[entre_aspas] <- gsub("''", "'", gsub("\\\\(.)", "\\1", pedacos[entre_aspas]))
  pedacos
}

nomes_das_colunas <- colunas_do_insert(linhas[1])
registros <- lapply(linhas, valores_do_insert)
if (any(lengths(registros) != length(nomes_das_colunas))) stop("INSERT com numero de valores diferente")
itens <- as.data.frame(do.call(rbind, registros), stringsAsFactors = FALSE)
names(itens) <- nomes_das_colunas
movimentos <- itens[itens$tipo_item == "M", c("cod_item", "cod_item_pai", "nome", "situacao")]
names(movimentos) <- c("codigo", "codigo_pai", "nome", "situacao")
movimentos$nome <- trimws(movimentos$nome)
if (anyDuplicated(movimentos$codigo)) stop("codigo de movimento repetido")

# O caminho de cada movimento ate' a raiz: o 1o passo diz de quem e' o ato (Magistrado
# ou Serventuario), o 2o, a categoria (Decisao, Julgamento, Despacho...).
pai_do_codigo <- stats::setNames(movimentos$codigo_pai, movimentos$codigo)
nome_do_codigo <- stats::setNames(movimentos$nome, movimentos$codigo)
caminho_ate_a_raiz <- function(codigo) {
  passos <- character(0)
  while (!is.na(codigo) && codigo %in% names(pai_do_codigo)) {
    if (codigo %in% passos) stop("ciclo na arvore em ", codigo)
    passos <- c(codigo, passos)
    codigo <- pai_do_codigo[[codigo]]
  }
  passos
}
caminhos <- lapply(movimentos$codigo, caminho_ate_a_raiz)
movimentos$ato_de <- vapply(caminhos, function(passos) unname(nome_do_codigo[passos[1]]), character(1))
movimentos$categoria <- vapply(caminhos, function(passos) {
  if (length(passos) < 2) NA_character_ else unname(nome_do_codigo[passos[2]])
}, character(1))
movimentos$ativo <- movimentos$situacao == "A"

.TPU_MOVIMENTOS <- data.frame(
  codigo = movimentos$codigo,
  codigo_pai = movimentos$codigo_pai,
  nome = enc2utf8(movimentos$nome),
  ato_de = enc2utf8(movimentos$ato_de),
  categoria = enc2utf8(movimentos$categoria),
  ativo = movimentos$ativo,
  stringsAsFactors = FALSE
)
.TPU_MOVIMENTOS <- .TPU_MOVIMENTOS[order(as.integer(.TPU_MOVIMENTOS$codigo)), ]
rownames(.TPU_MOVIMENTOS) <- NULL
.TPU_VERSAO <- VERSAO_DA_TPU

cat(nrow(.TPU_MOVIMENTOS), "movimentos;", sum(!.TPU_MOVIMENTOS$ativo), "inativos\n")
print(table(.TPU_MOVIMENTOS$ato_de, useNA = "ifany"))
print(table(.TPU_MOVIMENTOS$categoria, useNA = "ifany"))
save(.TPU_MOVIMENTOS, .TPU_VERSAO, file = file.path("R", "sysdata.rda"), compress = "xz")
