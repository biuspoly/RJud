# RJud 0.8.0

* Complemento do proprio tribunal: quando o processo e' de um tribunal que
  publica mais coisas de forma aberta, `acompanhar()` (e os lotes) consulta
  tambem a fonte dele (`fontes` ganha `"tribunal"`, ligado por padrao):
  - TRE-PA (API de transparencia do PJe): `objeto`, `polo_ativo`,
    `polo_passivo` e `transito_em_julgado` em `$dados`;
  - TJDFT (API publica de jurisprudencia): `$decisoes`, com os acordaos e as
    decisoes do processo (ementa, resultado, relator, orgao);
  - TRT2 e TRT23 (listas de processos aptos a julgamento): `aguardando`,
    `aguardando_desde`, `aguardando_magistrado` e `aguardando_lista`.
  As colunas entram em `$dados` de todo processo (`NA` quando nao se aplicam).
  Se a fonte do tribunal falhar, essas informacoes so' nao vem, e o motivo fica
  em `$erros`.
* O resumo de `acompanhar_lote()` ganha `transito_em_julgado`,
  `aguardando_desde` e `n_decisoes`.
* `monitorar()` continua consultando so' DataJud e DJEN, a menos que `fontes`
  seja informado.
* Correcao: processo da Justica Eleitoral falhava no DataJud, porque o RJud
  pedia o indice `api_publica_tre14` e o certo e' `api_publica_tre-pa`.
  `sigla_por_numero()` agora devolve `"TRE-PA"` (antes, `"TRE14"`).

# RJud 0.7.0

* O recurso no tribunal superior: `datajud_processo()` (e com ele `acompanhar()`
  e os lotes) procura o mesmo numero tambem no STJ (Justica Estadual e
  Federal), no TST (Trabalho) ou no TSE (Eleitoral). Os movimentos de la' entram
  com `grau = "SUP"` e, na linha do tempo de `acompanhar()`, com a sigla na
  frente (`"[STJ] ..."`); `$dados` ganha `tribunal_superior` e
  `classe_superior`. Desligue com `datajud_processo(..., superior = FALSE)`. Se
  a consulta ao superior falhar, sai um aviso e o resto continua.
* `$dados` traz tambem `sistema`, `formato`, `nivel_sigilo`, `municipio` e `uf`
  (o nome do municipio vem da API de localidades do IBGE, uma consulta por
  municipio por sessao).
* `$movimentos` do DataJud ganha a coluna `tribunal`; o resumo de
  `acompanhar_lote()` ganha `superior`.
* `monitorar()`: os movimentos que ja' existiam nao mudam de texto; os do
  superior aparecem como novidade na primeira rodada depois da atualizacao.

# RJud 0.6.0

* A chave do DataJud se atualiza sozinha: quando o DataJud recusa a chave em
  uso (HTTP 401), `datajud_processo()` (e com ele `acompanhar()` e os lotes) le
  a chave vigente na wiki do CNJ, tenta de novo e, se ela funcionar, passa a
  usa-la e a guarda em `tools::R_user_dir("RJud", "cache")` para as proximas
  sessoes. Num lote, a wiki e' lida uma vez so'.
* Nova `datajud_apikey_atualizar()`, para ler a chave na wiki quando quiser.
* `datajud_apikey()` resolve na ordem: `DATAJUD_APIKEY`, a chave lida na wiki
  (na sessao ou guardada), a embutida. Uma `DATAJUD_APIKEY` que o DataJud
  recusa e' deixada de lado na sessao, com aviso para apaga-la.
* `apikey` informada a mao em `datajud_processo()` continua sendo usada como
  veio, sem procurar outra.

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
