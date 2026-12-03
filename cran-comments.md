## R CMD check results

0 errors | 0 warnings | 0 notes

* Esta é a primeira submissão ao CRAN.

## Observações

* O pacote consulta duas APIs públicas e oficiais (DataJud, do Conselho
  Nacional de Justiça, e DJEN, o Diário de Justiça Eletrônico Nacional).
  Todos os exemplos que acessam a rede estão em `\donttest{}` (ou `\dontrun{}`
  quando precisam de um identificador obtido em tempo de execução), e os testes
  não dependem de internet.
* Não há autenticação, certificado nem credenciais: as duas fontes são abertas.
