# Camada de acompanhamento: junta as fontes do MESMO processo numa visao so.

#' Acompanha um processo reunindo as fontes publicas
#'
#' Para um mesmo numero, consulta as fontes escolhidas e devolve um objeto
#' unico. Duas fontes, ambas sem certificado e sem 2FA: DataJud (movimentos) e
#' DJEN (comunicacoes, com o texto da decisao e o link do PDF).
#'
#' No DataJud entra tambem o recurso no tribunal superior (STJ, TST ou TSE),
#' quando houver: os movimentos de la' aparecem na linha do tempo com a sigla
#' na frente (ex. `"[STJ] Conclusao"`) e `$dados` ganha `tribunal_superior` e
#' `classe_superior` (ver [datajud_processo()]).
#'
#' @section Complemento do proprio tribunal:
#' Alguns tribunais publicam, sem chave e sem login, mais do que o DataJud e o
#' DJEN trazem. Quando o processo e' de um deles, `acompanhar()` consulta tambem
#' essa fonte (`fontes` com `"tribunal"`, o padrao):
#' - **TRE-PA** (API de transparencia do PJe): `$dados` ganha `objeto`,
#'   `polo_ativo`, `polo_passivo` (as partes, como o TRE publica) e
#'   `transito_em_julgado`.
#' - **TJDFT** (API publica de jurisprudencia): `$decisoes` traz os acordaos e
#'   as decisoes do processo, com ementa, resultado, relator e orgao, mais
#'   recente primeiro (ate' 200, de 40 em 40, o maximo que o TJDFT devolve por
#'   vez; se houver mais, `attr(x$decisoes, "total_no_tjdft")` diz quantas).
#' - **TRT2** e **TRT23** (listas de processos aptos a julgamento): quando o
#'   processo esta' na lista, `$dados` ganha `aguardando` (a situacao, ex.
#'   instrucao encerrada aguardando sentenca), `aguardando_desde`,
#'   `aguardando_magistrado` e `aguardando_lista` (de que lista veio; a do TRT2 e'
#'   a do ultimo mes publicado). Cada lista e' baixada uma vez por sessao.
#'
#' As colunas entram em `$dados` de todo processo (`NA` quando nao se aplicam).
#' Se a fonte do tribunal falhar, essas informacoes so' nao vem: o motivo fica
#' em `$erros` (ex. `$erros[["tjdft"]]`) e o resto do processo vem inteiro.
#'
#' @param numero Numero CNJ do processo.
#' @param fontes Quais consultar: subconjunto de `c("datajud", "djen",
#'   "tribunal")`. `"tribunal"` e' o complemento do proprio tribunal, quando ele
#'   tem (ver acima).
#' @param ... Repassado a `djen_comunicacoes()` (ex. data_inicio).
#' @return Objeto `rjud_processo` com `$dados`, `$movimentos` (linha do tempo
#'   unificada: fonte, data, data_hora, descricao e categoria, a do movimento
#'   na tabela do CNJ, `NA` nas comunicacoes), `$comunicacoes` (texto + link),
#'   `$decisoes` (as do TJDFT; vazia nos outros tribunais), `$fontes` e `$erros`.
#'   `data` e as datas de `$dados` sao Date; `data_hora` e' POSIXct, so' nos
#'   movimentos do DataJud (ver [datajud_processo()]).
#' @examples
#' \donttest{
#' p <- acompanhar("1234567-89.2024.8.17.0001")
#' p
#' }
#' @export
acompanhar <- function(numero, fontes = c("datajud", "djen", "tribunal"), ...) {
  fontes_a_usar <- intersect(fontes, c("datajud", "djen", "tribunal"))

  dados <- tibble::tibble(numero = .formatar_cnj(numero),
                          tribunal = sigla_por_numero(numero) %||% NA_character_)
  comunicacoes <- tibble::tibble()
  decisoes <- .decisoes_vazias()
  linhas_do_tempo <- list()
  fontes_usadas <- character(0)
  erros <- character(0)

  if ("datajud" %in% fontes_a_usar) {
    resultado_datajud <- tryCatch(datajud_processo(numero),
                                  error = function(e) {erros[["datajud"]] <<- conditionMessage(e); NULL})
    if (!is.null(resultado_datajud)) {
      fontes_usadas <- c(fontes_usadas, "datajud")
      # O processo da Justica Federal de Minas tem numero do TRF1 e tramita no TRF6:
      # vale o tribunal onde o DataJud o achou, e nao o do numero.
      tribunal_do_datajud <- if ("tribunal" %in% names(resultado_datajud$dados)) resultado_datajud$dados$tribunal else NA_character_
      if (.da_justica_federal_de_minas(numero) && !is.na(tribunal_do_datajud[1])) {
        dados$tribunal <- tribunal_do_datajud[1]
      }
      if (nrow(resultado_datajud$dados)) dados <- merge_dados(dados, resultado_datajud$dados)
      if (nrow(resultado_datajud$movimentos)) {
        descricoes <- resultado_datajud$movimentos$descricao
        graus <- resultado_datajud$movimentos$grau
        tribunais <- resultado_datajud$movimentos$tribunal
        marcador <- rep("", length(descricoes))
        do_superior <- !is.null(graus) & !is.na(graus) & graus == "SUP"
        # mostra o grau na linha do tempo so' quando o processo tem mais de uma
        # instancia no tribunal de origem (senao mantem a saida enxuta de processo
        # de grau unico). O recurso no superior vem sempre marcado, com a sigla
        # dele: assim os movimentos de antes nao mudam de texto (o monitorar()
        # compara pelo texto).
        graus_de_origem <- unique(graus[!is.na(graus) & !do_superior])
        if (length(graus_de_origem) > 1) {
          marcador <- ifelse(is.na(graus) | !nzchar(graus), "", paste0("[", graus, "] "))
        }
        if (any(do_superior)) {
          sigla_superior <- if (is.null(tribunais)) "SUP" else ifelse(is.na(tribunais[do_superior]), "SUP", tribunais[do_superior])
          marcador[do_superior] <- paste0("[", sigla_superior, "] ")
        }
        descricoes <- paste0(marcador, descricoes)
        movimentos_datajud <- resultado_datajud$movimentos
        linhas_do_tempo[["datajud"]] <- tibble::tibble(
          fonte = "datajud",
          data = .como_data(movimentos_datajud$data),
          data_hora = if (is.null(movimentos_datajud$data_hora)) .data_hora_vazia(nrow(movimentos_datajud)) else movimentos_datajud$data_hora,
          descricao = descricoes,
          categoria = if (is.null(movimentos_datajud$categoria)) rep(NA_character_, nrow(movimentos_datajud)) else movimentos_datajud$categoria
        )
      }
    }
  }
  if ("djen" %in% fontes_a_usar) {
    resultado_djen <- tryCatch(djen_comunicacoes(numero = numero, ...),
                               error = function(e) {erros[["djen"]] <<- conditionMessage(e); NULL})
    if (!is.null(resultado_djen) && nrow(resultado_djen)) {
      fontes_usadas <- c(fontes_usadas, "djen")
      comunicacoes <- resultado_djen
      rotulo <- paste0("[comunicacao] ", resultado_djen$tipo %||% "",
                       ifelse(is.na(resultado_djen$documento %||% NA), "", paste0(" - ", resultado_djen$documento)),
                       " - ", resultado_djen$orgao %||% "")
      linhas_do_tempo[["djen"]] <- tibble::tibble(fonte = "djen", data = .como_data(resultado_djen$data),
                                                  data_hora = .data_hora_vazia(nrow(resultado_djen)),
                                                  descricao = rotulo,
                                                  categoria = rep(NA_character_, nrow(resultado_djen)))
    }
  }
  if ("tribunal" %in% fontes_a_usar) {
    dados <- merge_dados(dados, .dados_do_complemento_vazios())
    complemento <- .complemento_do_tribunal(numero)
    if (!is.null(complemento)) {
      resultado_tribunal <- tryCatch(complemento$consultar(numero),
                                     error = function(e) {erros[[complemento$nome]] <<- conditionMessage(e); NULL})
      if (!is.null(resultado_tribunal)) {
        fontes_usadas <- c(fontes_usadas, complemento$nome)
        if (nrow(resultado_tribunal$dados)) dados <- merge_dados(dados, resultado_tribunal$dados)
        if (!is.null(resultado_tribunal$decisoes)) decisoes <- resultado_tribunal$decisoes
      }
    }
  }

  movimentos <- if (length(linhas_do_tempo)) {
    movimentos_unificados <- do.call(rbind, linhas_do_tempo)
    # No mesmo dia, os movimentos com hora (DataJud) antes das comunicacoes (so' o dia).
    movimentos_unificados <- movimentos_unificados[order(movimentos_unificados$data, movimentos_unificados$data_hora,
                                                         decreasing = TRUE, na.last = TRUE), ]
    rownames(movimentos_unificados) <- NULL
    tibble::as_tibble(movimentos_unificados)
  } else tibble::tibble()

  structure(list(numero = .formatar_cnj(numero), dados = dados, movimentos = movimentos,
                 comunicacoes = comunicacoes, decisoes = decisoes, fontes = fontes_usadas,
                 erros = erros),
            class = "rjud_processo")
}

# combina duas 1-linhas preenchendo NAs (fontes se complementam). Coluna nova
# entra mesmo vazia (NA): assim as colunas de $dados sao as mesmas em todo processo.
merge_dados <- function(acumulado, complemento) {
  for (coluna in names(complemento)) {
    valor <- complemento[[coluna]][1]
    if (is.null(acumulado[[coluna]])) {
      acumulado[[coluna]] <- valor
    } else if (is.na(acumulado[[coluna]][1]) && !is.null(valor) && !is.na(valor) && nzchar(as.character(valor))) {
      acumulado[[coluna]] <- valor
    }
  }
  acumulado
}

#' Linha do tempo unificada de um processo (atalho)
#'
#' @inheritParams acompanhar
#' @return Uma tibble com fonte, data, data_hora, descricao e categoria (mais
#'   recente primeiro).
#' @examples
#' \donttest{
#' movimentacoes("1234567-89.2024.8.17.0001")
#' }
#' @export
movimentacoes <- function(numero, ...) {
  acompanhar(numero, ...)$movimentos
}

#' @export
print.rjud_processo <- function(x, ...) {
  cat("Processo:", x$numero, "\n")
  if (!is.null(x$dados$tribunal)) cat("Tribunal:", x$dados$tribunal[1] %||% "?", "\n")
  if ("classe" %in% names(x$dados) && !is.na(x$dados$classe[1])) cat("Classe:", x$dados$classe[1], "\n")
  if ("tribunal_superior" %in% names(x$dados) && !is.na(x$dados$tribunal_superior[1])) {
    cat("Recurso:", x$dados$tribunal_superior[1], "-", x$dados$classe_superior[1] %||% "?", "\n")
  }
  if ("objeto" %in% names(x$dados) && !is.na(x$dados$objeto[1])) {
    cat("Objeto:", substr(x$dados$objeto[1], 1, 100), "\n")
  }
  if ("transito_em_julgado" %in% names(x$dados) && !is.na(x$dados$transito_em_julgado[1])) {
    cat("Transito em julgado:", format(x$dados$transito_em_julgado[1]), "\n")
  }
  if ("aguardando" %in% names(x$dados) && !is.na(x$dados$aguardando[1])) {
    aguardando_desde <- x$dados$aguardando_desde[1]
    cat(sprintf("Aguardando: %s, desde %s (%s; %s)\n", x$dados$aguardando[1],
                if (is.na(aguardando_desde)) "?" else format(aguardando_desde), x$dados$aguardando_magistrado[1] %||% "?",
                x$dados$aguardando_lista[1] %||% "?"))
  }
  cat("Fontes:", paste(x$fontes %||% "-", collapse = ", "), "\n")
  qtd_movimentos <- if (!is.null(x$movimentos)) nrow(x$movimentos) else 0
  qtd_comunicacoes <- if (!is.null(x$comunicacoes)) nrow(x$comunicacoes) else 0
  cat(sprintf("Movimentos: %d | Comunicacoes (DJEN): %d\n", qtd_movimentos, qtd_comunicacoes))
  if (!is.null(x$decisoes) && nrow(x$decisoes)) cat(sprintf("Decisoes (TJDFT): %d\n", nrow(x$decisoes)))
  if (qtd_movimentos) {
    cat("\nUltimos movimentos:\n")
    ultimos <- utils::head(x$movimentos, 5)
    for (indice in seq_len(nrow(ultimos))) {
      cat(sprintf("  [%s] %s: %s\n", ultimos$fonte[indice], format(ultimos$data[indice]),
                  substr(ultimos$descricao[indice] %||% "", 1, 90)))
    }
  }
  if (length(x$erros)) {
    cat("\nFontes com erro:\n")
    for (fonte in names(x$erros)) cat(sprintf("  %s: %s\n", fonte, substr(x$erros[[fonte]], 1, 120)))
  }
  invisible(x)
}
