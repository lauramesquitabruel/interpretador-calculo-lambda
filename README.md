# interpretador-calculo-lambda

Interpretador de uma linguagem baseada no cálculo lambda tipado, escrito em Haskell com o gerador de parsers [Happy](https://haskell-happy.readthedocs.io/).

A linguagem tem números inteiros, booleanos, operadores aritméticos, booleanos e relacionais, `if`, expressões lambda com tipos, `let` e, como funcionalidade nova, **listas**.

## Como compilar e rodar

É preciso ter o GHC e o Happy instalados (por exemplo, `sudo apt install ghc happy` ou via `ghcup`/`cabal install happy`).

```sh
happy Parser.y          # gera o Parser.hs
ghc -o main Main.hs     # compila o interpretador
./main < exemplos/05_listas.lam
```

O programa é lido da entrada padrão. O interpretador verifica os tipos (`TypeChecker`) e depois avalia a expressão passo a passo (`Interpreter`), imprimindo o valor final.

Para rodar todos os exemplos:

```sh
for f in exemplos/*.lam; do echo "$f"; ./main < "$f"; done
```

## Sintaxe

| Construção | Exemplo |
|---|---|
| Números e booleanos | `42`, `true`, `false` |
| Aritméticos | `1 + 2 * 3 - 4` |
| Booleanos | `true && not false \|\| false` |
| Relacionais | `1 < 2`, `3 > 2`, `1 == 1` |
| Condicional | `if 1 < 2 then 10 else 20` |
| Lambda | `\x : Int . x + 1` |
| Aplicação | `(\x : Int . x + 1) 41` |
| Let | `let x = 5 in x * x` |
| Comentário | `-- até o fim da linha` |

Tipos: `Int`, `Bool`, funções `Int -> Bool` e listas `[Int]`.

## Funcionalidade nova: listas

| Construção | Significado | Tipo |
|---|---|---|
| `nil[T]` | lista vazia de elementos do tipo `T` | `[T]` |
| `e :: l` | coloca `e` na frente da lista `l` | `T -> [T] -> [T]` |
| `head l` | primeiro elemento | `[T] -> T` |
| `tail l` | lista sem o primeiro elemento | `[T] -> [T]` |
| `isnil l` | testa se a lista é vazia | `[T] -> Bool` |

O `::` é associativo à direita: `1 :: 2 :: nil[Int]` é a lista `[1, 2]`.

```
let l = 10 :: 20 :: 30 :: nil[Int] in
head (tail l)
-- resultado: Num 20
```

O que mudou em cada etapa:

- **Léxico** (`Lexer.hs`): tokens `nil`, `::`, `head`, `tail`, `isnil`, `[` e `]`.
- **Sintático** (`Parser.y`): regras para `nil[T]`, `e :: l` (com precedência entre os relacionais e o `+`), `head`/`tail`/`isnil` e o tipo `[T]`.
- **AST** (`Lexer.hs`): construtores `Nil Ty`, `Cons`, `IsNil`, `Head`, `Tail` e o tipo `TList Ty`.
- **TypeChecker**: todos os elementos de uma lista têm o mesmo tipo; `head`, `tail` e `isnil` só aceitam listas.
- **Interpreter**: uma lista é valor quando todos os seus elementos são valores; `head` e `tail` de lista vazia geram erro de execução.

## Exemplos

A pasta `exemplos/` tem um programa para cada parte da linguagem, com o resultado esperado no comentário do topo, e dois exemplos de erro (de tipo e de execução).

## Estrutura

- `Lexer.hs`: tokens, AST (`Expr`) e tipos (`Ty`), e o analisador léxico.
- `Parser.y`: gramática para o Happy.
- `TypeChecker.hs`: verificação de tipos.
- `Interpreter.hs`: substituição e semântica operacional de passo pequeno (chamada por valor).
- `Main.hs`: junta tudo: `lexer`, `parser`, `typecheck` e `eval`.
