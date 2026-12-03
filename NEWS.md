# RJud 0.4.0

* Primeira versão.
* Acompanha processos judiciais brasileiros por duas fontes públicas, sem
  certificado e sem autenticação em dois fatores: a API Pública do DataJud
  (classe, órgão e os movimentos de todas as instâncias) e o DJEN/Comunica
  (comunicações com o texto da decisão e a certidão em PDF).
* `acompanhar()` reúne as duas fontes num processo; `buscar_por_parte()`
  descobre processos pelo nome da parte ou pela OAB, varrendo o histórico;
  `acompanhar_lote()`, `baixar_decisoes()` e `monitorar()` fecham o ciclo.
