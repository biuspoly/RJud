# RJud 0.10.0

## Mudancas que podem pedir ajuste em codigo existente

* As datas de enfeite viram `NA`: 30/12/1899, 01/01/1900 e 01/01/1970, o "zero"
  de data que alguns sistemas gravam no lugar da data que falta. Em 30/12/2026,
  o DataJud tinha 2.367.474 processos do TJMG ajuizados em 01/01/1900 e 17 do
  TJSP em 30/12/1899; no portal do tribunal, esses processos tem data de verdade.
  Vale para `data_ajuizamento` e para todas as outras datas lidas das fontes.
  O arquivo de estado de `monitorar()` gravado pela 0.9.x continua valendo: o
  movimento com data de enfeite ja' visto nao volta como novidade.

## Novidades

* Nova `resultado_julgamento()`: como o processo foi julgado em cada instancia
  (procedente, improcedente, acordo, provido, nao provido...), pelos movimentos
  do DataJud e pela tabela de movimentos do CNJ. Recebe o numero, o resultado de
  `datajud_processo()` ou uma tabela de movimentos. A lista de codigos segue a do
  juscraper (Python), conferida codigo a codigo na tabela do CNJ que vem no pacote.

# RJud 0.9.1

## Correcoes

* `djen_comunicacoes()` sem termo de busca (so' `tribunal` e datas) parava na
  primeira pagina: nessa busca o DJEN informa como total o numero de itens da
  pagina, e a 0.9.0 parava quando chegava ao total (em 30/12/2026, um dia de um
  tribunal trouxe 1.000 de 2.788 comunicacoes). O total deixou de servir para
  parar: a busca segue ate' uma pagina incompleta, como antes da 0.9.0. Custa no
  maximo um pedido a mais, quando o total e' multiplo do tamanho da pagina.

## Novidades

* Datas do DataJud em milissegundos desde 1970 (`"1474982644000"`, 27/09/2016)
  agora sao lidas; antes viravam `NA`. Aparecem em poucos registros de alguns
  tribunais (em 27/12/2026, 5 de 1.000 no TRE-AM).

# RJud 0.9.0

## Mudancas que podem pedir ajuste em codigo existente

* As datas saem como data de verdade, e nao mais como texto: `data` (Date) nos
  movimentos, nas comunicacoes e na linha do tempo; `data_ajuizamento`,
  `transito_em_julgado` e `aguardando_desde` em `$dados`; `ultima_data` em
  `buscar_por_parte()`; `ultimo_mov_data` em `acompanhar_lote()`; as datas de
  `$decisoes`. Os movimentos do DataJud ganham `data_hora` (POSIXct). A hora
  fica como o tribunal escreveu, sem conversao de fuso (o "Z" do DataJud nem
  sempre e' UTC: na maioria dos tribunais e' a hora de Brasilia).
  Comparar com texto continua funcionando (`data >= "2026-01-01"`).
* `djen_comunicacoes()` junta numa linha o mesmo ato publicado para varios
  destinatarios (mesmo processo, dia e texto), com a coluna nova `copias`; com
  isso, `comunicacoes` em `buscar_por_parte()` conta atos, e `baixar_decisoes()`
  nao grava o mesmo texto varias vezes. Para uma linha por comunicacao, como o
  DJEN publica: `juntar_mesmo_ato = FALSE`.
* O `texto` das comunicacoes vem limpo: o HTML que parte dos tribunais manda
  vira texto corrido (o link vira o texto dele com o endereco entre
  parenteses), as entidades viram caracteres e saem os caracteres invisiveis e
  de controle e o espaco das pontas.
* `djen_comunicacoes(itens = )` vai de 5 a 1000 (abaixo de 5 o DJEN serve 5 assim
  mesmo e a paginacao saia errada; acima de 1000 ele da' erro).

## Novidades

* Justica Federal de Minas Gerais: o processo de antes de 19/08/2022 tem numero
  do TRF1 (`4.01.38xx`) e tramita no TRF6. `datajud_processo()` agora procura
  nos dois e junta os movimentos; antes, so' no TRF1, onde muitos nem estao (em
  29/12/2026, 12 de 15 numeros) e os outros param em 2022. Em `acompanhar()`,
  `$dados$tribunal` diz onde o processo esta'.
* Os movimentos do DataJud ganham `ato_de` (Magistrado ou Serventuario) e
  `categoria` (Decisao, Julgamento, Despacho, Escrivao/Diretor de Secretaria...),
  pela tabela de movimentos do CNJ (TPU, versao de 05/11/2026), que vem dentro
  do pacote. A linha do tempo de `acompanhar()` e as novidades de `monitorar()`
  trazem a `categoria`. Nova `tpu_movimentos()` mostra a tabela.
* `$dados$transito_em_julgado` passa a vir do DataJud em qualquer tribunal (o dia
  do ultimo movimento 848, "Transito em julgado"); antes, so' no TRE-PA.
* Processo que o DataJud nao tem: `$movimentos` vem vazio, mas com as colunas
  (antes, uma tabela sem colunas, em que filtrar dava erro).
* `djen_comunicacoes()` pede 1000 comunicacoes por pagina (antes, 50): muito
  menos pedidos, e menos recusa por excesso de pedidos (HTTP 429). O DJEN para
  de contar em 10 mil e nao entrega muito alem disso numa consulta; quando a
  consulta passa do limite,
  `attr(x, "falha")` agora diz isso, em vez de so' o codigo HTTP.

## Compatibilidade

* O arquivo de estado de `monitorar()` gravado pela versao anterior continua
  valendo: as chaves antigas sao convertidas na primeira rodada, e os movimentos
  ja' vistos nao voltam como novidade. Os movimentos do TRF6 dos processos de
  Minas aparecem como novidade uma vez (sao novos para o RJud).
* A `pasta` de `buscar_por_parte()` gravada pela versao anterior continua
  valendo: as janelas gravadas sao lidas no formato novo, sem pedir nada ao DJEN
  de novo. O tamanho da pagina deixou de contar como parte da busca, entao a
  pasta comecada com `itens = 50` nao e' recusada com o padrao novo.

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
