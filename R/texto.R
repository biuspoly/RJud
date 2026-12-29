# Limpeza do texto que as fontes mandam. Em 29/12/2026, num dia de comunicacoes do
# DJEN, 423 de 631 textos vinham em HTML (tabelas e negrito; STJ, TJAM, TJMG e TJPR),
# e alguns traziam caracteres invisiveis: marca de direcao (U+200E), espaco nao
# separavel e o travessao do windows-1252 gravado como controle (U+0096).

# O windows-1252 poe aspas, travessao, reticencias etc. de 0x80 a 0x9F, onde o Unicode
# tem controles (C1). Texto que passou pelo windows-1252 sem conversao traz esses
# controles; cada um volta ao caractere que era. Os cinco sem caractere saem.
.C1_DO_WINDOWS <- paste0("\u0080\u0082\u0083\u0084\u0085\u0086\u0087\u0088\u0089\u008a\u008b\u008c\u008e",
                         "\u0091\u0092\u0093\u0094\u0095\u0096\u0097\u0098\u0099\u009a\u009b\u009c\u009e\u009f")
.CARACTERE_DO_WINDOWS <- paste0("\u20ac\u201a\u0192\u201e\u2026\u2020\u2021\u02c6\u2030\u0160\u2039\u0152\u017d",
                                "\u2018\u2019\u201c\u201d\u2022\u2013\u2014\u02dc\u2122\u0161\u203a\u0153\u017e\u0178")

# Invisiveis e controles que saem (o tab e o fim de linha ficam): hifen oculto, largura
# zero, marcas de direcao, BOM, os C1 que o windows-1252 nao usa e os C0.
.INVISIVEIS <- paste0("[\u00ad\u200b-\u200f\u202a-\u202e\u2060-\u2064\ufeff\u0081\u008d\u008f\u0090\u009d",
                      "\u0001-\u0008\u000e-\u001f\u007f]")

# Caracteres invisiveis e de controle fora; quebras de linha num formato so' ("\n").
# Nao mexe em espacos nem junta linhas.
.sem_invisiveis <- function(texto) {
  if (!length(texto)) return(texto)
  texto <- enc2utf8(as.character(texto))
  tem_texto <- !is.na(texto)
  limpo <- texto[tem_texto]
  limpo <- chartr(.C1_DO_WINDOWS, .CARACTERE_DO_WINDOWS, limpo)
  limpo <- gsub(.INVISIVEIS, "", limpo, perl = TRUE)
  limpo <- gsub("\r\n?", "\n", limpo, perl = TRUE)
  limpo <- gsub("[\f\v\u2028\u2029]", "\n", limpo, perl = TRUE)
  limpo <- gsub("\u00a0", " ", limpo, fixed = TRUE)
  texto[tem_texto] <- limpo
  texto
}

# As tags que o RJud reconhece como HTML. So' estas saem: um "<" que nao abre uma delas
# (como em "<https://...>" ou "valor < 5") fica no texto.
.TAGS_HTML <- paste0("html|head|body|title|meta|link|style|script|p|br|hr|div|span|font|center|",
                     "table|thead|tbody|tfoot|tr|td|th|caption|col|colgroup|b|strong|i|em|u|s|strike|",
                     "small|big|sup|sub|ul|ol|li|dl|dt|dd|h[1-6]|a|img|blockquote|pre|label|section|",
                     "article|header|footer|o:p")
.TEM_HTML <- paste0("<(?:/?(?:html|body|p|br|div|span|table|tr|td|th|b|strong|i|em|u|font|li|ul|ol|h[1-6]|center|sup|sub|blockquote))\\b[^>]*>",
                    "|<a\\s[^>]*href\\s*=|</a\\s*>")

# Link: o texto dele e, entre parenteses, o endereco (que sairia junto com a tag).
.LINK_HTML <- "(?s)<a\\s[^>]*?href\\s*=\\s*[\"']?\\s*([^\"'\\s>]+)[\"']?[^>]*>(.*?)</a\\s*>"

# Entidades nomeadas comuns em texto juridico; as numericas (&#233; &#xE9;) saem pela conta.
.ENTIDADES <- c(
  nbsp = " ", quot = "\"", apos = "'", lt = "<", gt = ">",
  aacute = "\u00e1", Aacute = "\u00c1", agrave = "\u00e0", Agrave = "\u00c0", acirc = "\u00e2",
  Acirc = "\u00c2", atilde = "\u00e3", Atilde = "\u00c3", auml = "\u00e4", Auml = "\u00c4",
  eacute = "\u00e9", Eacute = "\u00c9", egrave = "\u00e8", Egrave = "\u00c8", ecirc = "\u00ea",
  Ecirc = "\u00ca", euml = "\u00eb", Euml = "\u00cb", iacute = "\u00ed", Iacute = "\u00cd",
  igrave = "\u00ec", Igrave = "\u00cc", icirc = "\u00ee", Icirc = "\u00ce", iuml = "\u00ef",
  Iuml = "\u00cf", oacute = "\u00f3", Oacute = "\u00d3", ograve = "\u00f2", Ograve = "\u00d2",
  ocirc = "\u00f4", Ocirc = "\u00d4", otilde = "\u00f5", Otilde = "\u00d5", ouml = "\u00f6",
  Ouml = "\u00d6", uacute = "\u00fa", Uacute = "\u00da", ugrave = "\u00f9", Ugrave = "\u00d9",
  ucirc = "\u00fb", Ucirc = "\u00db", uuml = "\u00fc", Uuml = "\u00dc", ccedil = "\u00e7",
  Ccedil = "\u00c7", ntilde = "\u00f1", Ntilde = "\u00d1", ordf = "\u00aa", ordm = "\u00ba",
  deg = "\u00b0", sect = "\u00a7", para = "\u00b6", middot = "\u00b7", laquo = "\u00ab",
  raquo = "\u00bb", ndash = "\u2013", mdash = "\u2014", lsquo = "\u2018", rsquo = "\u2019",
  sbquo = "\u201a", ldquo = "\u201c", rdquo = "\u201d", bdquo = "\u201e", hellip = "\u2026",
  bull = "\u2022", euro = "\u20ac", copy = "\u00a9", reg = "\u00ae", trade = "\u2122",
  sup1 = "\u00b9", sup2 = "\u00b2", sup3 = "\u00b3", frac12 = "\u00bd", times = "\u00d7"
)

.decodificar_entidades <- function(texto) {
  if (!any(grepl("&", texto, fixed = TRUE), na.rm = TRUE)) return(texto)
  for (nome in names(.ENTIDADES)) {
    texto <- gsub(paste0("&", nome, ";"), .ENTIDADES[[nome]], texto, fixed = TRUE)
  }
  texto <- .trocar_entidades_numericas(texto, "&#([0-9]{1,7});", 10L)
  texto <- .trocar_entidades_numericas(texto, "&#[xX]([0-9a-fA-F]{1,6});", 16L)
  # Por ultimo: "&amp;lt;" vira "&lt;", e nao "<".
  gsub("&amp;", "&", texto, fixed = TRUE)
}

.trocar_entidades_numericas <- function(texto, padrao, base) {
  com_entidade <- !is.na(texto) & grepl(padrao, texto, perl = TRUE)
  for (indice in which(com_entidade)) {
    achados <- regmatches(texto[indice], gregexpr(padrao, texto[indice], perl = TRUE))[[1]]
    for (achado in unique(achados)) {
      numero <- strtoi(sub(padrao, "\\1", achado, perl = TRUE), base = base)
      valido <- !is.na(numero) && numero > 0 && numero <= 0x10FFFF && !(numero >= 0xD800 && numero <= 0xDFFF)
      if (valido) texto[indice] <- gsub(achado, intToUtf8(numero), texto[indice], fixed = TRUE)
    }
  }
  texto
}

# HTML vira texto: paragrafo, quebra e linha de tabela viram fim de linha, celula vira
# espaco, e as outras tags saem.
.html_para_texto <- function(texto) {
  texto <- gsub("<(style|script|head)\\b[^>]*>.*?</\\1\\s*>", "", texto, perl = TRUE, ignore.case = TRUE)
  texto <- gsub("<!--.*?-->", "", texto, perl = TRUE)
  texto <- gsub(.LINK_HTML, "\\2 (\\1)", texto, perl = TRUE, ignore.case = TRUE)
  texto <- gsub("<br\\b[^>]*>", "\n", texto, perl = TRUE, ignore.case = TRUE)
  # Bloco abre e fecha em linha propria; linha de tabela e item de lista so' terminam a linha.
  texto <- gsub("<(p|div|h[1-6]|table|blockquote|ul|ol|center|hr)\\b[^>]*>", "\n", texto,
                perl = TRUE, ignore.case = TRUE)
  texto <- gsub("</(p|div|tr|li|h[1-6]|table|blockquote|ul|ol|center|dt|dd)\\s*>", "\n", texto,
                perl = TRUE, ignore.case = TRUE)
  texto <- gsub("</t[dh]\\s*>", " ", texto, perl = TRUE, ignore.case = TRUE)
  texto <- gsub(paste0("</?(", .TAGS_HTML, ")\\b[^>]*>"), "", texto, perl = TRUE, ignore.case = TRUE)
  # Entidades antes de arrumar os espacos: o &nbsp; de enfeite vira espaco e sai junto.
  texto <- .sem_invisiveis(.decodificar_entidades(texto))
  texto <- gsub("[ \t]+\n", "\n", texto, perl = TRUE)
  texto <- gsub("\n[ \t]+", "\n", texto, perl = TRUE)
  texto <- gsub("[ \t]{2,}", " ", texto, perl = TRUE)
  texto <- gsub("\n{3,}", "\n\n", texto, perl = TRUE)
  # Link cujo texto ja' e' o endereco: o endereco uma vez so'.
  texto <- gsub("(\\S+) \\(\\1\\)", "\\1", texto, perl = TRUE)
  trimws(texto)
}

# O teor de uma comunicacao: HTML vira texto, entidades viram caracteres, e os
# invisiveis saem (tambem os que vieram de entidade, como &#8203;). Texto sem HTML
# so' perde os invisiveis e o espaco das pontas, e ganha as entidades.
.limpar_texto <- function(texto) {
  if (!length(texto)) return(texto)
  texto <- .sem_invisiveis(texto)
  em_html <- !is.na(texto) & grepl(.TEM_HTML, texto, perl = TRUE, ignore.case = TRUE)
  texto[em_html] <- .html_para_texto(texto[em_html])
  texto[!em_html] <- trimws(.sem_invisiveis(.decodificar_entidades(texto[!em_html])))
  texto
}
