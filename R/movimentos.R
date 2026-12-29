# Categorias dos movimentos pela Tabela Processual Unificada (TPU) do CNJ. A tabela fica
# dentro do pacote (R/sysdata.rda, montada por data-raw/tpu_movimentos.R a partir do
# arquivo oficial do CNJ), entao nao custa consulta nenhuma.

# Codigo da TPU do transito em julgado.
.CODIGO_TRANSITO_EM_JULGADO <- "848"

#' Tabela de movimentos do CNJ (TPU) usada nas categorias
#'
#' A Tabela Processual Unificada de movimentos, do Conselho Nacional de Justica,
#' organiza os movimentos numa arvore: na raiz, de quem e' o ato (Magistrado ou
#' Serventuario); logo abaixo, a categoria (Decisao, Julgamento, Despacho, Voto
#' e Cooperacao Judiciaria, para o magistrado; Escrivao/Diretor de Secretaria,
#' Distribuidor, Oficial de Justica, Contador, Arquivista e Auxiliar da Justica,
#' para o serventuario). E' por ela que [datajud_processo()] preenche as colunas
#' `ato_de` e `categoria` dos movimentos.
#'
#' Os movimentos inativos ficam na tabela, porque os processos antigos os trazem.
#' @return Uma tibble com `codigo`, `codigo_pai`, `nome`, `ato_de`, `categoria`
#'   e `ativo`. A data da versao da TPU fica em `attr(x, "versao")`.
#' @source Sistema de Gestao de Tabelas Processuais Unificadas do CNJ (SGT),
#'   tabela de movimentos, arquivo "Dados - Mysql":
#'   <https://www.cnj.jus.br/sgt/versoes.php?tipo_tabela=M>.
#' @examples
#' tabela <- tpu_movimentos()
#' tabela[tabela$codigo == "848", ]
#' table(tabela$categoria)
#' @export
tpu_movimentos <- function() {
  tabela <- tibble::as_tibble(.TPU_MOVIMENTOS)
  attr(tabela, "versao") <- .TPU_VERSAO
  tabela
}

# ato_de e categoria de cada codigo de movimento; NA para codigo fora da TPU (os
# tribunais podem usar codigos proprios).
.categorias_dos_codigos <- function(codigos) {
  posicao <- match(as.character(codigos), .TPU_MOVIMENTOS$codigo)
  list(ato_de = .TPU_MOVIMENTOS$ato_de[posicao], categoria = .TPU_MOVIMENTOS$categoria[posicao])
}
