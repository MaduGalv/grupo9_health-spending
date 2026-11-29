# Gasto global em saúde, 2000 a 2023

Trabalho final da disciplina **CE302 – Elementos de Programação para Estatística** (UFPR).

## Integrantes

- Ana Gabriella Prestes da Silva
- Ana Teresa Throniecke Alves
- Maria Eduarda Neves Galvão

## Banco de dados

**Global Health Spending** (Gasto Global em Saúde), da Organização Mundial da Saúde (*Global Health Expenditure Database*, GHED), obtido pelo projeto TidyTuesday 2026, semana 16.

- Fonte original: <https://apps.who.int/nha/database>
- TidyTuesday: <https://github.com/rfordatascience/tidytuesday>
- Três tabelas: fonte do gasto (`health_spending`), esquemas de financiamento (`financing_schemes`) e finalidade do gasto (`spending_purpose`).
- 195 países, de 2000 a 2023.

## Links

- **Aplicativo Shiny:** <https://madunevesgalvao.shinyapps.io/Gasto-global-saude/>
- **Vídeo no YouTube:** <https://youtu.be/wG2_I_Z9W88>
- **Relatório (PDF):** [relatorio.pdf](relatorio.pdf)
- **Relatório (HTML):** [relatorio.html](relatorio.html)

## O que há neste repositório

```
.
├── README.md             este arquivo
├── relatorio.Rmd         código-fonte do relatório (R Markdown)
├── relatorio.html        relatório renderizado (HTML)
├── relatorio.pdf         relatório renderizado (PDF)
├── referencias.bib       referências bibliográficas
├── abnt.csl              estilo de citação ABNT
├── _bookdown.yml         rótulos "Figura" e "Tabela" em português
├── 00_preparo.R          baixa os dados e gera o painel usado no relatório e no app
└── app/
    ├── app.R             aplicativo Shiny (10 abas)
    ├── config_visual.R   cores, tema e formatos compartilhados
    └── dados/painel.rds  painel de dados já tratado
```

## Uso de inteligência artificial

Foi utilizada a ferramenta de inteligência artificial Claude (Anthropic) como apoio em diversas etapas deste trabalho: na apresentação, orientação e explicação de conceitos e de procedimentos desconhecidos de configuração (R, GitHub e shinyapps.io), tal como a revisão dos códigos do relatório e aplicativo e tradução e concatenação dos materiais utilizados para a confecção do projeto.
