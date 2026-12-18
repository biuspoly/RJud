# O cache do RJud (onde fica a chave do DataJud lida na wiki) vai para uma pasta
# temporaria: os testes nao tocam a pasta do usuario.
Sys.setenv(R_USER_CACHE_DIR = file.path(tempdir(), "rjud_cache_dos_testes"))
