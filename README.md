# RJud

Pacote R enxuto para **acompanhar processos judiciais por fontes publicas e
oficiais** — **sem certificado, sem 2FA, sem baixar autos e sem scraping de
tela**. Dado um numero de processo, reune as fontes do mesmo processo numa visao
unica.

Duas fontes, as duas interfaces oficiais de maquina e totalmente abertas:

- **DataJud** (API publica do CNJ) — classe, orgao, assuntos e **movimentos**
  (juntando todas as instancias do processo: 1o grau, recurso no tribunal e o
  **recurso no tribunal superior** — STJ, TST ou TSE, pelo mesmo numero), mais
  sistema (PJe, SAJ...), fisico ou eletronico, nivel de sigilo e o municipio do
  orgao julgador.
- **DJEN / Comunica** (nacional) — **comunicacoes** (intimacoes/citacoes) com o
  **texto inteiro da decisao** e a **certidao em PDF** (baixada pelo `hash`).

O nome do municipio vem da API de localidades do **IBGE** (publica, sem chave):
o DataJud manda so' o codigo.

Quando o processo e' de um tribunal que publica mais coisas de forma aberta, o
RJud consulta tambem a fonte dele (ver [Complemento do proprio
tribunal](#complemento-do-proprio-tribunal)): hoje **TRE-PA**, **TJDFT**,
**TRT2** e **TRT23**.

## Escopo (de proposito)

So a parte publica/confiavel. Nao ha download de autos — isso exigiria
credenciamento/vinculo ou sessao logada com 2FA, que fica fora deste pacote.
O que voce ganha: **acompanhamento de tramitacao** (movimentos + comunicacoes),
o **teor das decisoes** publicadas (texto e PDF) e dados cadastrais, cruzando as
duas fontes.

> Por que DataJud e DJEN na base? Porque sao as unicas fontes que funcionam **em
> off, sem certificado e sem 2FA, em qualquer ramo da Justica** — inclusive na
> Justica do Trabalho, onde o webservice MNI e' fechado para advogado/empresa (so
> orgao publico com convenio). As fontes de um tribunal so' entram como
> complemento, e so' as abertas (sem chave, sem login, sem captcha). Autos
> completos nao saem por aqui em ramo nenhum.

## Instalacao

```r
# install.packages("remotes")
remotes::install_local("RJud")   # ou aponte para o repositorio
```

Depende de: `httr2`, `jsonlite`, `tibble`.

## Uso

```r
library(RJud)

# Acompanhar um processo (DataJud + DJEN)
p <- acompanhar("0000000-00.0000.8.17.0000")
p                      # resumo no console (print method)
p$movimentos           # linha do tempo unificada (DataJud + DJEN)
p$comunicacoes         # comunicacoes do DJEN: data, tipo, orgao, advogados
                       # (nome + OAB, ex. "FULANO (OAB SP 405141)"), texto (teor),
                       # link (PDF), hash (certidao)
p$decisoes             # acordaos e decisoes (so' TJDFT; vazia nos outros)
p$erros                # a fonte que falhou e o motivo (as outras vem inteiras)

# Atalho: so a linha do tempo
movimentacoes("0000000-00.0000.8.17.0000")

# Fontes isoladas, se preferir
datajud_processo("0000000-00.0000.8.17.0000")
djen_comunicacoes(numero = "0000000-00.0000.8.17.0000")
djen_comunicacoes(nome = "RAZAO SOCIAL LTDA")          # por parte

# Baixar a certidao (PDF oficial) de uma comunicacao, pelo hash
com <- djen_comunicacoes(numero = "0000000-00.0000.8.17.0000")
djen_baixar_teor(com$hash[1], "certidao.pdf")
# (o campo `link` e' o visualizador do PJe, em HTML e com login; o PDF publico
#  em off vem da certidao pelo `hash`. O teor em texto ja vem na coluna `texto`.)
```

`acompanhar()` nunca "quebra" por uma fonte: se uma falhar, segue com a outra e
guarda o motivo em `p$erros`. DataJud e DJEN ja insistem sozinhos (retry com
espera crescente) quando o servidor estrangula (HTTP 429).

### O recurso no tribunal superior

Quando o processo sobe, o numero nao muda. Por isso o RJud procura o mesmo
numero tambem no superior que recebe o recurso: **STJ** (Justica Estadual e
Federal), **TST** (Trabalho) ou **TSE** (Eleitoral). E' uma consulta a mais por
processo, na mesma API do DataJud.

```r
p <- acompanhar("0000000-00.0000.4.01.0000")
p$dados$tribunal_superior   # "STJ" (NA se o processo nao subiu)
p$dados$classe_superior     # "Recurso Especial"
p$movimentos                # os do STJ vem com "[STJ]" na frente da descricao

datajud_processo("0000000-00.0000.4.01.0000", superior = FALSE)   # sem essa consulta
```

Os outros dados novos ficam em `p$dados`: `sistema`, `formato` (Eletronico ou
Fisico), `nivel_sigilo` (0 = publico), `municipio` e `uf`. Nos superiores o
DataJud manda o sistema como "Invalido"; o RJud deixa `NA`. Codigo de municipio
que nao existe no IBGE (acontece) tambem fica `NA`.

### Justica Federal de Minas Gerais (TRF1 e TRF6)

Minas Gerais saiu do TRF1 para o TRF6 em 19/08/2022, e os processos mantiveram
o numero, que continua dizendo TRF1 (`4.01.38xx`). No DataJud, muitos so' estao
no TRF6; outros estao nos dois, com o andamento do TRF1 parado em 2022. Para
esses numeros, o RJud procura nos dois (o TRF6 primeiro) e junta os movimentos;
`p$dados$tribunal` diz onde o processo esta'. `sigla_por_numero()` continua
dizendo o que o numero diz (`"TRF1"`).

### Categorias dos movimentos e transito em julgado

Cada movimento do DataJud vem com `ato_de` (Magistrado ou Serventuario) e
`categoria` (Decisao, Julgamento, Despacho, Escrivao/Diretor de Secretaria,
Distribuidor, Oficial de Justica...), pela tabela de movimentos do CNJ (a TPU),
que vem dentro do pacote: nenhuma consulta a mais. Num levantamento de
29/12/2026 em 16 tribunais, praticamente todos os movimentos tinham codigo da
TPU, e so' 8% eram atos do juiz; o resto, andamento de cartorio.

```r
m <- datajud_processo("0000000-00.0000.8.17.0000")$movimentos
subset(m, ato_de == "Magistrado")             # so' o que o juiz fez
subset(m, categoria == "Julgamento")          # sentencas e acordaos
tpu_movimentos()                              # a tabela (versao em attr(, "versao"))
```

`p$dados$transito_em_julgado` traz o dia do ultimo movimento "Transito em
julgado" (codigo 848 da TPU), em qualquer tribunal e instancia, e por isso
tambem sai no resumo de `acompanhar_lote()`.

### Resultado do julgamento

`resultado_julgamento()` diz como o processo foi julgado em cada instancia
(procedente, improcedente, acordo, provido, nao provido...), pelo movimento de
julgamento que o tribunal registrou no DataJud:

```r
resultado_julgamento("0000000-00.0000.8.17.0000")
# tribunal, grau, resultado, codigo, descricao, data, data_hora, demais_resultados
```

E' o que o tribunal registrou, e nao a leitura da decisao. Com mais de um
julgamento na mesma instancia, vale o primeiro, e os outros ficam em
`demais_resultados` (a sentenca pode ter sido anulada depois). Os embargos de
declaracao nao contam como resultado. Instancia sem movimento de julgamento sai
com `resultado` `NA`, o que nao quer dizer pendente: o DataJud pode nao ter o
movimento. A lista de codigos segue a do juscraper (Python), conferida na tabela
do CNJ que vem no pacote.

### Datas

As datas saem como data de verdade: `data` e' Date, e `data_hora` (so' nos
movimentos do DataJud) e' POSIXct. Da' para filtrar e ordenar direto
(`subset(m, data >= Sys.Date() - 30)`), e o formato e' o mesmo para todas as
fontes (o DataJud escreve a data de ajuizamento de um jeito num tribunal e de
outro noutro).

A hora fica como o tribunal escreveu, sem conversao de fuso: o "Z" que o DataJud
poe na hora nem sempre e' UTC. Em 29/12/2026, na maioria dos tribunais a hora
dos movimentos se concentrava no expediente de Brasilia, ou seja, era a hora de
Brasilia com o rotulo errado; converter mudaria o dia dos movimentos da
madrugada. O POSIXct sai no fuso fixo de Brasilia (-03:00).

As datas de enfeite viram `NA`: 30/12/1899, 01/01/1900 e 01/01/1970, o "zero" de
data que alguns sistemas gravam no lugar da data que falta. Em 30/12/2026, o
DataJud tinha 2.367.474 processos do TJMG ajuizados em 01/01/1900; no portal do
tribunal, a distribuicao tem data de verdade.

### Comunicacoes do DJEN

- **O mesmo ato publicado para varios destinatarios vira uma linha.** O DJEN
  publica uma comunicacao por destinatario, com o mesmo texto. O RJud junta as
  de mesmo processo, dia e texto; a coluna `copias` diz quantas o DJEN tinha, e
  `advogados` traz os de todas. `djen_comunicacoes(juntar_mesmo_ato = FALSE)`
  devolve uma linha por comunicacao, como o DJEN publica.
- **O texto vem limpo.** Parte dos tribunais manda o teor em HTML (tabelas,
  negrito): ele vira texto corrido, com as quebras de linha no lugar. Saem
  tambem as entidades (`&atilde;` vira a letra) e os caracteres invisiveis.
- **Paginas de 1000.** O DJEN atende ate' 1000 comunicacoes por pagina: menos
  pedidos, menos recusa por excesso de pedidos. A busca segue ate' uma pagina
  incompleta (o total que o DJEN informa nao serve para isso: na busca so' com
  tribunal e data, ele vem igual ao numero de itens da pagina).
- **Ate' uns 10 mil por consulta.** O DJEN para de contar em 10 mil e nao
  entrega muito alem disso numa consulta so': passou disso, `attr(x, "falha")`
  avisa, e o caminho e' dividir o periodo (`buscar_por_parte()` com `janela_dias`)
  ou filtrar o tribunal.

### Complemento do proprio tribunal

Alguns tribunais publicam, sem chave e sem login, mais do que o DataJud e o
DJEN trazem. Quando o processo e' de um deles, `acompanhar()` (e com ele
`acompanhar_lote()`) consulta tambem essa fonte:

| Tribunal | Fonte | O que acrescenta |
|---|---|---|
| TRE-PA | API de transparencia do PJe do TRE-PA | `objeto`, `polo_ativo`, `polo_passivo` (as partes, como o TRE publica) e `transito_em_julgado` |
| TJDFT | API publica de jurisprudencia do TJDFT | `p$decisoes`: acordaos e decisoes do processo, com ementa, resultado, relator e orgao |
| TRT2 | Lista mensal de processos aptos a julgamento (1o e 2o grau) | `aguardando` (a situacao), `aguardando_desde`, `aguardando_magistrado`, `aguardando_lista` |
| TRT23 | Lista de processos aptos a julgamento | as mesmas colunas `aguardando...` |

```r
p <- acompanhar("0000000-00.0000.5.02.0000")
p$dados$aguardando         # "Processos com instrucao processual encerrada aguardando prolacao de sentenca"
p$dados$aguardando_desde   # 2025-03-11 (Date)
p$dados$aguardando_lista   # "TRT2 11/2026 (1o grau)": a lista do ultimo mes publicado

acompanhar("0000000-00.0000.8.07.0000")$decisoes      # TJDFT
acompanhar("0000000-00.0000.5.02.0000", fontes = c("datajud", "djen"))   # sem o complemento
```

- As colunas entram em `p$dados` de todo processo, com `NA` quando nao se
  aplicam (processo de outro tribunal, ou que nao esta' na lista).
- **Se a fonte do tribunal falhar, essas informacoes so' nao vem.** O motivo
  fica em `p$erros` (ex. `p$erros[["tjdft"]]`), aparece no resumo do console e
  na coluna `erro` de `acompanhar_lote()`, e o resto do processo vem inteiro.
- As listas do TRT2 (cerca de 5 MB por grau) e do TRT23 sao baixadas uma vez
  por sessao; num lote, os outros processos usam a mesma. Lista que falhou nao
  e' tentada de novo por 10 minutos.
- A lista do TRT2 e' a do ultimo mes publicado: o processo pode ter sido
  julgado depois dela. `aguardando_lista` diz de que mes e'.
- `monitorar()` nao consulta o complemento (as novidades sao os movimentos);
  passe `fontes` se quiser.

Ficaram de fora, por ora: TJAM e TJGO (o webservice pede usuario e senha),
TJPA (o webservice nao devolveu nenhum processo), TRT3 (a lista so' existe num
painel do Power BI), TRT24 (a API pede token) e TRT8 (lista por mes, sem nada a
mais por processo).

## Fluxo completo de acompanhamento

Tres verbos fecham o ciclo — descobrir, acompanhar em lote e monitorar:

```r
# 1) Descobrir os processos de uma parte (por razao social, via DJEN)
procs <- buscar_por_parte(nome = "RAZAO SOCIAL LTDA")
procs$numero

# 1a) So' de um tribunal (filtro de "estado/justica"). uf_oab e' a UF da OAB do
#     advogado, NAO o estado do processo -- para isso use `tribunal`.
procs <- buscar_por_parte(nome = "RAZAO SOCIAL LTDA", tribunal = "TJPE")

# 1b) Varrer o passado: janelas de 30 dias, de hoje ate' 2 anos atras
procs <- buscar_por_parte(nome = "RAZAO SOCIAL LTDA",
                          data_inicio = Sys.Date() - 730, janela_dias = 30)
procs           # numero, tribunal, comunicacoes (quantas), ultima_data

# 1b') Varredura longa que pode cair no meio: com `pasta`, cada janela completa
#      vai para o disco. Rodar de novo com a mesma pasta busca so' as que faltaram.
procs <- buscar_por_parte(nome = "RAZAO SOCIAL LTDA", data_inicio = Sys.Date() - 730,
                          janela_dias = 30, pasta = "busca_razao_social")

# 1c) Por ADVOGADO (nome, nao OAB). Util quando a parte e' intimada pelo advogado
#     e nao aparece por nome.
procs <- buscar_por_parte(advogado = "NOME DO ADVOGADO", data_inicio = Sys.Date() - 730)

# 1d) Varios criterios de uma vez (partes e/ou advogados). Mesmos ... de
#     buscar_por_parte (tribunal, data_inicio, janela_dias...).
#  - todas = TRUE (padrao): AFUNILA, so' onde TODOS aparecem (empresa + socio)
procs <- buscar_por_partes(c("RAZAO SOCIAL LTDA", "NOME DO SOCIO"), tribunal = "TJPE")
#  - parte + advogado: so' onde a parte E o advogado aparecem
procs <- buscar_por_partes(nomes = "RAZAO SOCIAL LTDA", advogados = "NOME DO ADVOGADO")
#  - todas = FALSE: JUNTA, qualquer um (grafias diferentes da mesma)
procs <- buscar_por_partes(c("RAZAO SOCIAL", "RAZAO SOCIAL LTDA"), todas = FALSE)

# 2) Acompanhar todos de uma vez -> uma tabela-resumo (1 linha por processo)
tab <- acompanhar_lote(procs$numero)
tab                               # tribunal, classe, superior, transito, aguardando desde,
                                  # nº de movimentos/comunicacoes/decisoes, ultimo...
attr(tab, "detalhes")[[1]]        # objeto completo do 1º processo

# 2b) Quer os objetos completos direto (como rodar acompanhar() em cada um)?
objs <- acompanhar_lote(procs$numero, detalhado = TRUE)   # lista nomeada por numero
objs[[1]]$movimentos              # movimentos e comunicacoes de cada processo

# 3) Baixar as decisoes publicadas (texto + PDF) numa pasta por processo
baixar_decisoes(procs$numero, pasta = "decisoes")
# decisoes/<digitos>/001_2026-11-10_Intimacao.txt  (+ .pdf)

# 4) Monitorar: rode periodicamente; volta so o que e' NOVO desde a ultima vez
novidades <- monitorar(procs$numero, arquivo = "estado.rds")
# guarde "estado.rds" e rode num agendador (cron) para acompanhamento continuo
```

> Limite da descoberta: o DJEN so acha processo que teve **comunicacao no
> periodo**. Sem `data_inicio`, `buscar_por_parte()` faz uma consulta unica (so o
> recente). Com `data_inicio`, varre de `data_fim` ate' `data_inicio` em janelas
> de `janela_dias`, somando o que achar — e' assim que processo antigo aparece.

> Resultado incompleto nunca passa calado: janela que o DJEN recusou (mesmo
> depois das novas tentativas, inclusive a que passou das cerca de 10 mil
> comunicacoes que o DJEN entrega por consulta) sai num aviso e em
> `attr(procs, "janelas_com_falha")`; janela que parou no limite de paginas
> (`max_paginas`) sai noutro aviso e em `attr(procs, "janelas_no_limite")` — use
> `janela_dias` menor para nome com muita comunicacao. Com `pasta`, a busca
> retomada noutro dia continua a mesma (vale o `data_fim` gravado), e a pasta de
> outra busca e' recusada em vez de misturar.

> Progresso: as funcoes que iteram (`buscar_por_parte`, `buscar_por_partes`,
> `acompanhar_lote`, `baixar_decisoes`, `monitorar`) mostram o andamento no
> console (`[i/n] ...`) — em varredura longa da' para ver o pacote vivo, em vez de
> ficar no escuro achando que travou. Desligue com `progresso = FALSE`, ou
> silencie tudo com `suppressMessages(...)`. (O nome generico demais — ex. so'
> "FOCO" — e' o que faz a varredura demorar: ele casa com meio mundo e pagina
> muito; use a razao social inteira e, se der, `tribunal = "..."`.)

## Chave e endpoints (se mudarem)

**A chave do DataJud se atualiza sozinha.** O CNJ a troca de tempos em tempos
e publica a vigente na [wiki](https://datajud-wiki.cnj.jus.br/api-publica/acesso/).
Quando o DataJud recusa a chave em uso, o RJud le a nova na wiki, tenta de novo
e, se ela funcionar, guarda na pasta de cache do usuario
(`tools::R_user_dir("RJud", "cache")`), para as proximas sessoes ja' sairem com
ela. Nao precisa atualizar o pacote nem mexer em nada.

```r
datajud_apikey()             # mostra a chave em uso
datajud_apikey_atualizar()   # le a vigente na wiki agora (normalmente nao precisa)

# se quiser fixar uma chave a mao:
Sys.setenv(DATAJUD_APIKEY = "NOVA_CHAVE")     # ou no ~/.Renviron
# se um endpoint mudar:
Sys.setenv(DATAJUD_BASE_URL = "https://...")
Sys.setenv(DJEN_BASE_URL   = "https://...")
Sys.setenv(DATAJUD_WIKI_URL = "https://...")
```

Precedencia: `DATAJUD_APIKEY` (env) -> a lida na wiki (na sessao ou guardada)
-> `datajud_apikey_publica()` (a embutida). Uma `DATAJUD_APIKEY` que o DataJud
recusar e' deixada de lado com um aviso. Passar `apikey = ` direto em
`datajud_processo()` usa a chave como veio, sem procurar outra.
Para `datajud`/`djen` nao ha credenciamento nem certificado.

## Arquivos

- `R/tribunais.R` — registro de numeracao CNJ (sigla por numero, alias DataJud,
  os dois tribunais da Justica Federal de Minas).
- `R/fontes.R` — as duas fontes (DataJud, DJEN) e o download do PDF do teor.
- `R/datas.R` — leitura das datas das fontes (Date e POSIXct, sem converter fuso).
- `R/texto.R` — limpeza do texto (HTML, entidades, caracteres invisiveis).
- `R/movimentos.R` — categorias dos movimentos pela TPU do CNJ (`R/sysdata.rda`,
  montada por `data-raw/tpu_movimentos.R` a partir do arquivo oficial).
- `R/complementos.R` — as fontes de um tribunal so' (TRE-PA, TJDFT, TRT2, TRT23).
- `R/acompanhar.R` — consolidacao das fontes e o metodo de impressao.
- `R/lote.R` — buscar por parte (com varredura do passado), buscar por varias
  partes (afunilar ou juntar), acompanhar em lote, baixar as decisoes (texto +
  PDF) e monitorar novidades.
