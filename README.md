# Projeto Integrador 3 - Desenvolvimento de um Interpretador

Este repositorio foi desenvolvido para a disciplina de Projeto Integrador 3, ministrada pela Profa. Dra. Ana Paula, no curso de Engenharia de Computacao da Unipampa.

O objetivo central e o desenvolvimento incremental de um interpretador funcional, progredindo desde a captura de tokens ate a execucao final do codigo.

## Integrantes do Grupo

Todos os documentos e codigos foram desenvolvidos de forma colaborativa pelos alunos:
* Giovana Piazza
* Luis Maccalli
* Rodrigo Chaves
* Samuel Martins

## Tecnologias e Ferramentas

* **Linguagem Principal:** Python 3.x
* **Ambiente:** Linux/Ubuntu
* **Conceitos Aplicados:** Linguagens Formais, Automatos, Analise Lexica, Sintatica e Semantica.

## Estrutura do Projeto

A organizacao do repositorio reflete as etapas de evolucao do interpretador:

| Pasta | Componente | Descricao |
| :--- | :--- | :--- |
| **Parte 1** | Lexer e Parser | Transformacao do codigo fonte em tokens e verificacao da gramatica. |
| **Parte 2** | Codigo Intermediario | Geracao de uma representacao estruturada (AST/Tres Enderecos). |
| **Parte 3** | Interpretador Final | Integracao total e execucao do programa fonte. |

## Detalhamento das Etapas

### Parte 1: Front-end do Compilador
Nesta fase, focamos na construcao do **Lexer** (analisador lexico), responsavel por ler o fluxo de caracteres e identificar os simbolos da linguagem, e do **Parser** (analisador sintatico), que valida se a sequencia de simbolos respeita as regras gramaticais definidas.

### Parte 2: Sintese de Codigo
Desenvolvimento do modulo de **Codigo Intermediario**. Esta etapa atua como uma ponte entre o parser e a execucao final, permitindo uma representacao mais abstrata e facilitando futuras otimizacoes ou portabilidade da linguagem.

### Parte 3: Back-end e Execucao
Implementacao da logica de execucao final. O interpretador percorre a estrutura gerada nas etapas anteriores e realiza as operacoes em tempo de execucao, consolidando o fluxo completo:
Codigo Fonte -> Tokens -> Arvore Sintatica -> Codigo Intermediario -> Execucao.

## Como Executar

Para testar o interpretador em qualquer uma das fases, siga os passos abaixo:

1. Certifique-se de ter o Python 3 instalado:
   ```bash
   python3 --version
