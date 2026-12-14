# RJud 0.5.0

* `buscar_por_parte()` e `buscar_por_partes()` ganham `pasta`: cada janela da
  varredura e' gravada em disco assim que chega, e rodar de novo com a mesma
  pasta busca so' as janelas que faltaram. A pasta guarda os parametros da
  busca e recusa outra busca; sem `data_fim`, a retomada usa o fim gravado.
* Janela que falha deixou de contar como "0 comunicacoes" sem aviso: sai um
  aviso com as janelas que faltaram e o atributo `janelas_com_falha`.
* `djen_comunicacoes()` marca o resultado com `attr(x, "falha")` quando o DJEN
  recusa uma pagina (antes devolvia as paginas anteriores como se fossem tudo) e
  com `attr(x, "limite_paginas")` quando para em `max_paginas` com a ultima
  pagina cheia; `buscar_por_parte()` avisa essas janelas (`janelas_no_limite`).
* `datajud_apikey_publica()` passa a trazer a chave vigente do CNJ (a anterior
  responde HTTP 401). O 401 do DataJud agora diz onde achar a chave nova e como
  usa-la sem esperar uma versao do pacote (`DATAJUD_APIKEY`).
* `classificar_decisao()`: os acentos do codigo viraram escapes Unicode (o
  CRAN exige codigo R em ASCII); os rotulos devolvidos sao os mesmos.

# RJud 0.4.0

* Primeira versão.
* Acompanha processos judiciais brasileiros por duas fontes públicas, sem
  certificado e sem autenticação em dois fatores: a API Pública do DataJud
  (classe, órgão e os movimentos de todas as instâncias) e o DJEN/Comunica
  (comunicações com o texto da decisão e a certidão em PDF).
* `acompanhar()` reúne as duas fontes num processo; `buscar_por_parte()`
  descobre processos pelo nome da parte ou pela OAB, varrendo o histórico;
  `acompanhar_lote()`, `baixar_decisoes()` e `monitorar()` fecham o ciclo.
