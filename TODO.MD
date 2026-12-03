# Checklist LPCP
## iremos dar a volta por cima como nunca foi feito antes na historia porque somos #goated

## Implementação 
- [x] ~~Análise léxica (scanner Alex)~~
- [x] ~~Gramática reconhecida pelo Parsec~~
- [x] ~~Esqueleto do Parser~~
- [x] ~~Tabela de Símbolos~~
- [x] ~~Pilha de escopos~~
- [x] ~~Tabela de subprogramas~~
- [x] ~~ESBOÇO das mensagens de erro~~
- [x] ~~declarações, atribuições, conversões, coerções etc... de tipos simples~~
- [x] ~~expressões aritméticas, relacionais, lógicas~~
- [x] ~~shout/SHOUT e listen com buffer !!! (I/O)~~
- [x] ~~if/else, while...perform, forRegular e forEach (runBlock)~~
- [x] ~~separação de execução e leitura do código-fonte~~
- [x] ~~declaração de subprograma~~
- [x] ~~passagem por valor e por "referência" (valor-resultado)~~ 
- [x] ~~[DEBUG] Print da Tabela de Símbolos dos escopos~~
- [x] ~~[DEBUG] Print da Tabela de Subprogramas~~
- [x] ~~[DEBUG] Print da Pilha de Escopos~~
- [ ] [LOG] Refinar mensagens de erros
- [ ] [LOG] Separar erros léxicos de erros sintáticos
- [x] ~~[BUG] Estouro de pilha em chamada recursiva de subprograma~~
- [x] ~~[TO-DO] Comentario de linha~~
- [ ] [TO-DO] Regras de produção das matrizes
- [ ] [TO-DO] Acesso indexado aos elementos das matrizes
- [ ] [TO-DO] Verificação dos limites dos índices
- [ ] [TO-DO] Expressões suportadas pelo tipo matriz
- [ ] [TO-DO] Tipos definidos pelo usuário
- [ ] [TO-DO] Return em qualquer ponto do subprograma, inclusive dentro de Stmts // nao vamos fazer
- [x] [TO-DO] Contador global dos escopos (colocar no State do Parsec)
- [x] [TO-DO] ~~typeName~~
- [x] [TO-DO] ~~get_default_value~~
- [ ] [TO-DO] showValue
- [ ] [TO-DO] valueType
- [x] [TO-DO] ~~compatible~~
- [x] [TO-DO] ~~compareVals~~
- [x] [TO-DO] ~~convert~~
- [x] [TO-DO] ~~coerce~~

# IMPLEMENTAÇÃO DOS PROBLEMAS
- [x] ~~Problema 1 - expressões e comandos~~
- [x] ~~Problema 2 - leitura I/O e estruturas condicionais~~
- [ ] Problema 3 - matrizes e operações em matrizes
- [ ] Problema 4 - números racionais, tipo definido pelo usuário e <strike>subprogramas </strike>
- [x] ~~Problema 5 - _mdc_, <strike> subprogramas, passagem de parâmetros </strike> e recursão~~
- [ ] Problema 6 - Árvore Binária de Busca, tipo definido pelo usuário

# DETECÇÃO DE ERROS
- [ ] **MELHORAR SINALIZAÇÃO DOS ERROS**

### (1A) Introdução e detecção de erros léxicos
- [x] (1A01) Detectar caractere inválido.

### (1B) Introdução e detecção de erros sintáticos
- [x] (1B01) Detectar ausência da palavra-chave `main`. - 
- [x] (1B02) Detectar ausência de `{`. 
- [x] (1B03) Detectar ausência de `}`. 
- [x] (1B04) Detectar comando fora do bloco da `main`.
- [x] (1B05) Detectar código após o encerramento do bloco da `main`.
- [x] (1B06) Detectar subprograma com estrutura incompleta.
- [ ] (1B07) Detectar declaração de `main` antes dos subprogramas.
- [ ] (1B08) Detectar ausência do tipo da variável.
- [ ] (1B09) Detectar ausência do identificador da variável.
- [ ] (1B10) Detectar ausência de ponto e vírgula.
- [x] (1B11) Detectar declaração com ordem incorreta dos elementos.
- [x] (1B12) Detectar ausência do operador de atribuição.
- [x] (1B13) Detectar ausência do operando à esquerda.
- [x] (1B14) Detectar ausência do operando à direita.
- [x] (1B15) Detectar operador binário sem segundo operando.
- [x] (1B16) Detectar operador binário sem primeiro operando.
- [x] (1B17) Detectar parênteses não fechados.
- [x] (1B18) Detectar parênteses em posição inválida.
- [x] (1B19) Detectar operadores consecutivos inválidos.
- [x] (1B20) Detectar expressão vazia.

### (2) Declaração e escopo de variáveis
- [x] (2A) Detectar variáveis omitidas (não declaradas).
- [x] (2B) Detectar variáveis duplicadas no mesmo escopo.
- [ ] (2C) Testar acesso a variáveis duplicadas em escopos distintos e não aninhados.
- [ ] (2D) Testar acesso a variáveis duplicadas em escopos distintos e aninhados.

### (3) Compatibilidade e coerção de tipos
- [x] (3A) Identificar e testar coerções permitidas, mostrando as operações de compatibilização de tipos.
  - [x] (3A1) Testar coerção entre `int` e `float`.
- [x] (3B) Misturar tipos incompatíveis e testar a detecção de erros.
  - [x] (3B1) Testar incompatibilidade entre `int` e `string`.

### (4) Parâmetros de subprogramas
- [X] (4A) Testar supressão de parâmetros (quantidade insuficiente de argumentos). **sinaliza bem o erro**
- [X] (4B) Testar excesso de parâmetros (quantidade excedente de argumentos). **sinaliza bem o erro** 
- [ ] (4C) Testar alteração dos tipos dos parâmetros.
- [ ] (4D) Verificar se os parâmetros são alterados ou permanecem inalterados corretamente após a execução do subprograma.
