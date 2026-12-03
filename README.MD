### Este repositório refere-se à implementação da linguagem _Imagine_, desenvolvida ao longo da matéria de _Linguagens de Programação: Conceitos e Paradigmas_.

_*Autores:* Alexandre Ribeiro, Carolina Nunes, Julia Guilhermino, Mariana Emerenciano_

# Dependências
- Linguagem de programação: Haskell
- Analisador léxico: Alex
- Analisador sintático: Parsec
- Packages do haskell: Data, Containers

# Compilação e Execução

Para compilação e execução conjunta, o scipt *_run.sh_* foi incluído. Para rodá-lo, a partir do diretório root, entre no diretório _imagine/src_ e execute o script run.sh

```
cd imagine/src
./run.sh
```

Caso um erro de permissão seja retornado, execute o seguinte comando (ainda dentro de _imagine/src_) antes de executar o script novamente

```
chmod +x run.sh
```


# Compilação

1 - Execute o comando abaixo para chamar o Alex sobre o _"scanner.x"_
```
alex scanner.x
```
2 - Isso gerará um arquivo chamado _"scanner.hs"_. Renomeie-o para _"Scanner.hs"_
3 - Agora, compile a _file_ com o ghc
```
ghc Scanner.hs
```

4 - Agora, compile o arquivo _"parser.hs"_ com o ghc
``` 
ghc parser.hs
```

# Execução

5 - Execute o arquivo criado na etapa anterior, acompanhado do _path_ para o programa que deve ser interpretado
```
./parserV1 programaV1.pe
```



