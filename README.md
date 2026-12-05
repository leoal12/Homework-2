# TI0111 — Statistics for Engineers (Homework 2)

Repositório do Trabalho Computacional 2 da disciplina **Estatística para Engenharia (TI0111)** — UFC.

## Integrantes da Equipe

| Nome | Matrícula | Contribuições |
| :--- | :---: | :--- |
| Gabriel Sampaio | 580201 | *(a preencher)* |
| João Pedro Alencar | 582416 | *(a preencher)* |
| Leonardo Alves | 580988 | Estrutura do repositório e Questão 1 (código em R e gráficos) |
| Noah Antunes | 582280 | *(a preencher)* |

> **Parâmetro da equipe (Questão 1):** maior matrícula $M = 582416 \implies M \bmod 100 = 16 \implies p = 0.05 + \frac{16}{200} = 0.13$.

## Estrutura do Repositório

```text
Homework-2/
├── R/
│   └── questao1.R      # Código em R da Questão 1
├── figures/
│   ├── q1_pmf.png      # Gráfico da PMF de X ~ Bin(50, 0.13)
│   └── q1_cdf.png      # Gráfico da CDF de X ~ Bin(50, 0.13)
├── README.md
└── .gitignore
```

## Dependências e Execução

* **R** (testado em R 4.6.1).
* **Pacotes externos:** nenhum obrigatório para a Questão 1 (utiliza apenas R base).

Para executar o script da Questão 1 a partir da raiz do repositório:

```bash
Rscript R/questao1.R
```

O script exibe os cálculos no console e salva os gráficos em `figures/`.
