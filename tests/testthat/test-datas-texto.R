# Leitura das datas e limpeza do texto. Tudo offline.

test_that("as datas das fontes viram Date e POSIXct, sem converter fuso", {
  datas <- .ler_datas(c("20261109103045", "20261109", "2026-11-19T08:44:45.000Z",
                        "2026-12-10T17:38:48.714000Z", "2026-11-19T08:44Z", "2026-12-22",
                        "22/12/2026", "2026-11-19T08:44:45-02:00", "lixo", NA, "2026-02-30"))
  expect_s3_class(datas$data, "Date")
  expect_s3_class(datas$data_hora, "POSIXct")
  expect_equal(format(datas$data),
               c("2026-11-09", "2026-11-09", "2026-11-19", "2026-12-10", "2026-11-19", "2026-12-22",
                 "2026-12-22", "2026-11-19", NA, NA, NA))
  # A hora e' a escrita: o "Z" e o "-02:00" nao mudam nada.
  expect_equal(format(datas$data_hora, "%Y-%m-%d %H:%M:%S"),
               c("2026-11-09 10:30:45", NA, "2026-11-19 08:44:45", "2026-12-10 17:38:48",
                 "2026-11-19 08:44:00", NA, NA, "2026-11-19 08:44:45", NA, NA, NA))
  expect_equal(attr(datas$data_hora, "tzone"), "Etc/GMT+3")
})

test_that("milissegundos desde 1970 viram a data e a hora do relogio UTC", {
  datas <- .ler_datas(c("1474982644000", "1474934400000", "147498264400", "14749826440000"))
  expect_equal(format(datas$data), c("2016-09-27", "2016-09-27", NA, NA))
  expect_equal(format(datas$data_hora, "%Y-%m-%d %H:%M:%S"),
               c("2016-09-27 13:24:04", "2016-09-27 00:00:00", NA, NA))
})

test_that("as datas de enfeite viram NA, em qualquer formato; as vizinhas ficam", {
  datas <- .ler_datas(c("19000101000000", "18991230000000", "1970-01-01T00:00:00.000Z", "01/01/1900",
                        "0000000000000", "19000102000000", "18991231", "1970-01-02", "19691231"))
  expect_equal(format(datas$data), c(NA, NA, NA, NA, NA, "1900-01-02", "1899-12-31", "1970-01-02", "1969-12-31"))
  expect_true(all(is.na(datas$data_hora[1:5])))
})

test_that("a meia-noite do inicio do antigo horario de verao nao vira NA", {
  # Em 04/11/2018 os relogios pularam de 00:00 para 01:00 em Brasilia.
  datas <- .ler_datas("2018-11-04T00:30:00.000Z")
  expect_equal(format(datas$data_hora, "%Y-%m-%d %H:%M:%S"), "2018-11-04 00:30:00")
})

test_that(".como_data aceita Date, texto e vazio", {
  expect_equal(.como_data(as.Date("2024-01-02")), as.Date("2024-01-02"))
  expect_equal(.como_data("2024-01-02T10:00:00.000Z"), as.Date("2024-01-02"))
  expect_equal(.como_data(NULL), as.Date(character(0)))
})

test_that("HTML vira texto, com as quebras de linha no lugar", {
  html <- paste0("<html><body><table style='width: 100%'><tr><td colspan=\"3\"><b>AREsp 1/XX</b></td></tr>",
                 "<tr><td>RELATOR</td><td>:</td><td><b>MINISTRO INVENTADO</b></td></tr></table>",
                 "<p>Decis&atilde;o: n&atilde;o conhe&ccedil;o.</p><p>Intime-se.<br>Bras&iacute;lia</p></body></html>")
  expect_equal(.limpar_texto(html),
               paste0("AREsp 1/XX\nRELATOR : MINISTRO INVENTADO\n\n",
                      "Decis\u00e3o: n\u00e3o conhe\u00e7o.\n\nIntime-se.\nBras\u00edlia"))
})

test_that("<br> com atributos quebra a linha, e o &nbsp; de enfeite nao sobra nas pontas", {
  # Como no cabecalho das atas que um tribunal manda em HTML (29/12/2026).
  html <- paste0("<p><span style=\"font-family: times;\">&nbsp;</span></p><table><tr><td>",
                 "<span>Poder Judici&aacute;rio</span><br style=\"font-size: medium;\" />",
                 "<span>TRIBUNAL INVENTADO&nbsp;</span></td></tr></table><p>&amp;lt; Ata&#160;1</p>")
  expect_equal(.limpar_texto(html), "Poder Judici\u00e1rio\nTRIBUNAL INVENTADO\n\n&lt; Ata 1")
})

test_that("link vira o texto dele com o endereco; texto sem HTML perde so' as pontas", {
  # Texto corrido com um link no meio, como um tribunal manda (29/12/2026).
  expect_equal(.limpar_texto("Manual em: <a href= https://exemplo.invalid/m.pdf > MANUAL.PDF </a> Caso seja"),
               "Manual em: MANUAL.PDF (https://exemplo.invalid/m.pdf) Caso seja")
  expect_equal(.limpar_texto("<p>Veja <a href=\"https://exemplo.invalid\">https://exemplo.invalid</a>.</p>"),
               "Veja https://exemplo.invalid.")
  expect_equal(.limpar_texto("   PODER JUDICIARIO\t\n  Juiz   \n\n  "), "PODER JUDICIARIO\t\n  Juiz")
})

test_that("invisivel que chega como entidade numerica tambem sai", {
  expect_equal(.limpar_texto("a&#8203;b&#8288;c&#160;d &#150; e"), "abc d \u2013 e")
  expect_equal(.limpar_texto("<p>a&#8203;b&#160;&#160;c</p>"), "ab c")
})

test_that("o que parece tag mas nao e' HTML fica no texto", {
  expect_equal(.limpar_texto("Ver <https://exemplo.invalid/x> e valor < 5 > 3"),
               "Ver <https://exemplo.invalid/x> e valor < 5 > 3")
  # Texto sem HTML: as quebras de linha e os espacos ficam como vieram.
  expect_equal(.limpar_texto("Linha 1\n\n\nLinha   2\r\nLinha 3"), "Linha 1\n\n\nLinha   2\nLinha 3")
})

test_that("invisiveis saem, o C1 do windows-1252 volta ao caractere, entidades viram letras", {
  expect_equal(.limpar_texto("I \u0096 DEFIRO\u0085"), "I \u2013 DEFIRO\u2026")
  expect_equal(.limpar_texto("\u200eCF/1988,\u00a0art.\u00ad 5\u200b\ufeff"), "CF/1988, art. 5")
  expect_equal(.limpar_texto("a\u0001b\u007fc\td"), "abc\td")
  expect_equal(.limpar_texto("caf&#233; &#xE9; &amp;lt; &ordm;"), "caf\u00e9 \u00e9 &lt; \u00ba")
  expect_equal(.limpar_texto(c(NA, "")), c(NA, ""))
  expect_equal(.limpar_texto(character(0)), character(0))
})
