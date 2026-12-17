# PGCON0001: Prova 2 (Modelo B), Estrutura de Capital e Emissão de Debêntures em R
<p align="left">
  <a href="https://orcid.org/0009-0006-3594-920X" target="_blank">
    <img src="https://img.shields.io/badge/ORCID-0009--0006--3594--920X-A6CE39?style=flat&logo=orcid&logoColor=white" alt="ORCID" />
  </a>
  <img src="https://img.shields.io/badge/R-4.6.1-276DC3?style=flat&logo=r&logoColor=white" alt="R 4.6.1" />
  <img src="https://img.shields.io/badge/RStudio-IDE-75AADB?style=flat&logo=rstudio&logoColor=white" alt="RStudio" />
</p>

Resolução da Prova 2 (Modelo B) da disciplina Métodos Quantitativos Aplicados (`PGCON0001`), do Programa de Pós-Graduação em Ciências Contábeis da Universidade Federal do Pará (PPGC/ICSA/UFPA), executada em R / RStudio com equivalência aos comandos do Stata indicados na Folha de apoio.

* **Discente:** Jeancarlos S Soares (Matrícula: `****89778888`)
* **Professor:** Dr. Rinaldo de Sousa Guimarães
* **Período:** 2026.2
* **Base de dados:** `Base_Prova_B.xlsx` (painel balanceado com 50 companhias abertas brasileiras não financeiras, de 2020 a 2024, $N = 250$).

## Arquivos do repositório

```text
.
├── Base_Prova_B.xlsx                      # Base de dados original (abas dados e dicionario)
├── P2_PGCON0001_Jeancarlos_Soares.R       # Script R completo (Questoes 1 a 7)
├── P2_PGCON0001_Jeancarlos_S_Soares.Rmd   # Fonte R Markdown do relatorio
├── P2_PGCON0001_Jeancarlos_S_Soares.pdf   # PDF final entregue na disciplina
├── fig_Q2_normalidade_2024.png            # Histogramas e Q-Q plots (alav e ativo, 2024)
├── fig_Q3_alav_por_nm_2024.png            # Boxplot de alav por Novo Mercado (2024)
├── fig_Q4_correlacoes_alav_2024.png       # Dispersoes alav x tang e alav x roa (2024)
├── fig_Q5_diagnostico_mqo_2024.png        # Diagnostico de residuos do MQO original (2024)
├── fig_Q5_comparacao_winsor_2024.png      # Q-Q plot antes e depois da winsorizacao (5%-95%)
├── fig_Q6_logit_classificacao.png         # Probabilidades estimadas e matriz de confusao (Logit)
├── fig_Q7_painel_comparacao_roa.png       # Coeficientes (Pooled, EF, EA) e alav x roa
└── README.md
```

## Resumo dos resultados ($\alpha = 5\%$)

| Questão | Amostra | Método / Teste | Stata | R | Resultado principal |
| :---: | :--- | :--- | :--- | :--- | :--- |
| **Q1** | Conceitual | Múltipla escolha (5 itens) | - | Conferência numérica | Gabarito: A, B, D, C, E |
| **Q2** | 2024 ($n=50$) | Normalidade (Shapiro-Wilk) | `swilk alav ativo` | `shapiro.test()` | `alav` normal ($p=0{,}1329$); `ativo` não normal ($p<0{,}0001$) |
| **Q3** | 2024 ($n=50$) | Comparação `alav` por `nm` | `sdtest`, `ttest`, `ranksum` | `var.test()`, `t.test(..., var.equal=TRUE)`, `wilcox.test()` | Teste $t$ clássico adequado; sem diferença ($t=0{,}8191$; $p=0{,}4168$) |
| **Q4** | 2024 ($n=50$) | Correlações Pearson e Spearman | `pwcorr`, `spearman` | `Hmisc::rcorr()` | Pearson: `tang` ($r=0{,}3287$; $p=0{,}0198$); Spearman: `roa` ($\rho=-0{,}3426$; $p=0{,}0149$) |
| **Q5** | 2024 ($n=50$) | MQO, pressupostos e winsorização | `regress`, `swilk`, `estat vif`, `estat hettest`, `winsor2` | `lm()`, `shapiro.test()`, `car::vif()`, `car::ncvTest()`, `winsorizar()` | Resíduos não normais ($p=0{,}0075$) corrigidos com winsorização 5%-95% ($p=0{,}5033$; $R^2_{\text{aj}}=0{,}2569$; `roa` com $p=0{,}0081$) |
| **Q6** | 2020-2024 ($N=250$) | Logit binário (`debent`) | `logit`, `logit, or`, `estat class` | `glm(..., binomial)`, `exp(coef())` | $LR\,\chi^2(4)=92{,}33$ ($p<0{,}0001$); `ln_ativo` ($\text{OR}=2{,}5423$) e `alav` ($\text{OR}=1{,}0736$) significativos; EGM $=76{,}00\%$ |
| **Q7** | 2020-2024 ($N=250$) | Painel (Pooled, EF, EA) | `xtset`, `xtreg`, `xttest0`, `hausman`, `xtserial` | `plm()`, `pFtest()`, `plmtest()`, `phtest()`, `pwfdtest()`, `vcovHC()` | EA escolhido (Hausman $p=0{,}6306$); Wooldridge indica autocorrelação ($p=0{,}0048$), corrigida via EP *cluster* por `id`; `roa` $=-0{,}8843$ ($p<0{,}0001$) |

## Como reproduzir

1. Abra o projeto `PGCON0001_P2_Modelo_B.Rproj` no RStudio (validado em R 4.6.1, Windows x86\_64).
2. Execute o script completo para reproduzir as saídas no console e gerar as 7 figuras:
   ```r
   source("P2_PGCON0001_Jeancarlos_Soares.R", echo = TRUE)
   ```
3. Compile o PDF a partir do arquivo R Markdown (requer `rmarkdown` e TinyTeX/LaTeX):
   ```r
   rmarkdown::render("P2_PGCON0001_Jeancarlos_S_Soares.Rmd")
   ```

## Referências

* FÁVERO, L. P.; BELFIORE, P. *Manual de análise de dados*: estatística e modelagem multivariada com Excel®, SPSS® e Stata®. Rio de Janeiro: Elsevier, 2017.
* GUJARATI, D. N.; PORTER, D. C. *Econometria básica*. 5. ed. Porto Alegre: AMGH, 2011.
* STEVENSON, W. J. *Estatística aplicada à administração*. São Paulo: Harbra, 2001.
