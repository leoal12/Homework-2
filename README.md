# TI0111 — Statistics for Engineers (Homework 2)

Repositório do Trabalho Computacional 2 da disciplina **Estatística para Engenharia (TI0111)** — UFC.

## Integrantes da Equipe

Todas as quatro questões (desenvolvimento teórico, implementação em R, simulações, gráficos e redação do relatório) foram elaboradas e revisadas de forma colaborativa por toda a equipe.

| Nome | Matrícula | Contribuições |
| :--- | :---: | :--- |
| Gabriel Sampaio | 580201 | Desenvolvimento teórico, implementação e validação dos scripts em R, e redação/revisão do relatório em LaTeX |
| João Pedro Alencar | 582416 | Modelagem estatística, análise numérica e geração de gráficos em R, e redação/revisão do relatório em LaTeX |
| Leonardo Alves | 580988 | Organização do repositório Git, implementação em R, compilação e revisão final do relatório em LaTeX/PDF |
| Noah Antunes | 582280 | Desenvolvimento teórico, simulações em R, verificação dos resultados e redação/revisão do relatório em LaTeX |

> **Parâmetro da equipe (Questão 1):** maior matrícula $M = 582416 \implies M \bmod 100 = 16 \implies p = 0.05 + \frac{16}{200} = 0.13$.

## Estrutura do Repositório

```text
Homework-2/
├── R/
│   ├── questao1.R               # Código em R da Questão 1
│   ├── questao2.R               # Código em R da Questão 2
│   ├── questao3.R               # Código em R da Questão 3
│   └── questao4.R               # Código em R da Questão 4
├── figures/
│   ├── q1_pmf.png               # Gráfico da PMF de X ~ Bin(50, 0.13)
│   ├── q1_cdf.png               # Gráfico da CDF de X ~ Bin(50, 0.13)
│   ├── q2_comparacao.png        # Simulação Binomial exata vs. PMF de Poisson
│   ├── q3_hist_boxmuller.png    # Histograma das temperaturas via Box-Muller
│   ├── q3_hist_rnorm.png        # Histograma das temperaturas via rnorm
│   ├── q4_dispersao_ols.png     # Dispersão (T vs X) e reta ajustada por OLS
│   └── q4_residuos.png          # Resíduos vs. valores ajustados (OLS)
├── report/
│   ├── main.tex                 # Arquivo principal do relatório em LaTeX
│   ├── main.pdf                 # Relatório compilado em PDF
│   └── sections/
│       ├── questao1.tex         # Seção da Questão 1
│       ├── questao2.tex         # Seção da Questão 2
│       ├── questao3.tex         # Seção da Questão 3
│       └── questao4.tex         # Seção da Questão 4
├── README.md
└── .gitignore
```

## Dependências e Execução

* **R** (testado em R 4.6.1).
* **Pacotes externos (análise):** nenhum (todos os scripts das Questões 1 a 4 utilizam apenas R base).
* **Compilação do relatório (opcional):** `pdfLaTeX` (por exemplo, via Overleaf ou `tinytex` no R).

Para executar os scripts de cada questão a partir da raiz do repositório:

```bash
Rscript R/questao1.R
Rscript R/questao2.R
Rscript R/questao3.R
Rscript R/questao4.R
```

Cada script exibe os cálculos numéricos no console e salva os respectivos gráficos em `figures/`. Todos utilizam a semente fixa `set.seed(582416)` para garantir a reprodutibilidade das simulações.

Para recompilar o PDF do relatório a partir de `report/`:

```bash
Rscript -e "tinytex::pdflatex('main.tex')"
```
