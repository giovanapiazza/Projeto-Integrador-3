# Projeto Integrador III — interpretador Lisp

Interpretador acadêmico de uma linguagem inspirada em Lisp, desenvolvido na disciplina de Projeto Integrador III do curso de Engenharia de Computação da Unipampa, ministrada pela professora Ana Paula. O projeto usa Python e PLY para transformar texto em tokens, construir a árvore sintática, gerar código e executar instruções em uma máquina virtual de pilha.

## Etapas

| Etapa | Código | O que faz |
| --- | --- | --- |
| 1. Análise léxica e sintática | [lexer.py](Parte_1/lexer.py), [sintatica.py](Parte_1/sintatica.py) e [interpretador.py](Parte_1/interpretador.py) | Exemplos de tokenização, análise sintática e avaliação de expressões básicas. |
| 2. Código intermediário | [codigo_intermediario.py](Parte_2/codigo_intermediario.py) | Usa um exemplo embutido para mostrar os tokens, a AST, a análise semântica e o código de três endereços. |
| 3. Máquina virtual | [final.py](Parte_3/final.py) | Gera instruções para a máquina virtual de pilha e executa expressões no prompt `LISP>`. As funções definidas ficam disponíveis durante a sessão. |

## Executar

A partir da raiz do repositório, com Python 3 e um ambiente virtual ativo.

~~~bash
python -m pip install ply==3.11
python Parte_3/final.py
~~~

Digite uma expressão por vez no prompt.

| Entrada | Resultado |
| --- | --- |
| `(+ 2 3)` | `RES: 5` |
| `(defun identidade (x) x)` | Define a função. |
| `(identidade 7)` | `RES: 7` |
| `(eq 2 2)` | `RES: 1` |

O console exibe automaticamente o valor das expressões. Encerre com Ctrl+D no Linux ou macOS.

Para experimentar as etapas anteriores.

~~~bash
python Parte_1/lexer.py
python Parte_1/interpretador.py
python Parte_2/codigo_intermediario.py
~~~

O demonstrador `sintatica.py` ainda falha quando executado sozinho porque chama o parser sem inicializar um lexer. Na etapa final, a gramática aceita os exemplos acima, mas rejeita alguns tokens reservados, como `print`. O PLY pode exibir avisos da gramática ao gerar as tabelas de análise.

## Equipe

Giovana Piazza, Luis Maccalli, Rodrigo Chaves e Samuel Martins.
