# ==============================================================================
# UNIVERSIDADE FEDERAL DO PARA (UFPA)
# INSTITUTO DE CIENCIAS SOCIAIS APLICADAS (ICSA)
# PROGRAMA DE POS-GRADUACAO EM CIENCIAS CONTABEIS (PPGC)
#
# Disciplina : Metodos Quantitativos Aplicados (PGCON0001)
# Professor  : Dr. Rinaldo de Sousa Guimaraes
# Avaliacao  : Prova 2 - Modelo B
# Discente   : Jeancarlos da Silva Soares (Matricula: 202689770007)
# Data       : Dezembro de 2026
# Ambiente   : R 4.6.1 / RStudio (alternativa reproduzivel ao Stata)
#
# Instrucoes de execucao:
#   1. Mantenha este script na mesma pasta de "Base_Prova_B.xlsx".
#   2. Execute via RStudio (Ctrl + Shift + S) ou source("P2_PGCON0001_Jeancarlos_Soares.R").
#   3. Todos os resultados de auditoria sao impressos no console e as 7 figuras
#      em alta resolucao (300 dpi) sao salvas na pasta de trabalho.
# ==============================================================================

# ------------------------------------------------------------------------------
# BLOCO 0: Pacotes, reproducibilidade e preparacao da base
# Equivalente Stata:
#   import excel "Base_Prova_B.xlsx", sheet("dados") firstrow clear
#   gen ln_ativo = ln(ativo)
# ------------------------------------------------------------------------------
if (!require("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(
  readxl, dplyr, ggplot2, gridExtra,   # leitura, manipulacao e graficos
  psych, Hmisc,                        # descritivas e correlacoes com p-valor
  car, lmtest,                         # pressupostos MQO (VIF, ncvTest, bptest)
  plm, knitr                           # dados em painel e tabelas
)

set.seed(2026)  # Garante reprodutibilidade do jitter nos graficos
alpha <- 0.05   # Nivel de significancia adotado em toda a prova

arquivo <- "Base_Prova_B.xlsx"
if (!file.exists(arquivo)) {
  stop("Arquivo 'Base_Prova_B.xlsx' nao encontrado no diretorio de trabalho: ", getwd())
}

base <- readxl::read_excel(arquivo, sheet = "dados") |>
  dplyr::mutate(
    id       = factor(id),
    ano      = as.integer(ano),
    ln_ativo = log(ativo)
  )

base_2024 <- base |> dplyr::filter(ano == 2024)
pdata     <- plm::pdata.frame(base, index = c("id", "ano"))

cat("======================================================================\n")
cat("BLOCO 0: AUDITORIA DA BASE DE DADOS\n")
cat("======================================================================\n")
print(plm::pdim(pdata))
cat("Valores ausentes (NA) por coluna:\n")
print(colSums(is.na(base)))
cat(sprintf("Recorte 2024 (Questoes 2 a 5): n = %d observacoes\n\n", nrow(base_2024)))

# ==============================================================================
# BLOCO Q1: Conferencia numerica e gabarito da Questao 1
# ==============================================================================
cat("======================================================================\n")
cat("QUESTAO 1: CONFERENCIA NUMERICA E GABARITO\n")
cat("======================================================================\n")

p_sw_q1a         <- 0.42
decisao_q1a      <- ifelse(p_sw_q1a <= alpha, "Rejeita H0", "Nao rejeita H0")
r_q1c            <- -0.65
r2_q1c           <- r_q1c^2
intensidade_q1c  <- dplyr::case_when(
  abs(r_q1c) < 0.40 ~ "Fraca",
  abs(r_q1c) < 0.70 ~ "Moderada",
  TRUE              ~ "Forte"
)
or_q1e           <- 1.80
var_pct_odds_q1e <- (or_q1e - 1) * 100

cat(sprintf("Q1-a | p = %.2f > %.2f -> %s\n", p_sw_q1a, alpha, decisao_q1a))
cat(sprintf("Q1-c | r = %.2f | |r| = %.2f (%s) | r^2 = %.4f (%.2f%%)\n",
            r_q1c, abs(r_q1c), intensidade_q1c, r2_q1c, r2_q1c * 100))
cat(sprintf("Q1-e | OR = %.2f -> variacao na chance (odds) = +%.1f%%\n\n",
            or_q1e, var_pct_odds_q1e))

gabarito_q1 <- data.frame(
  Item        = c("1a", "1b", "1c", "1d", "1e"),
  Alternativa = c("A", "B", "D", "C", "E"),
  Assunto     = c(
    "Normalidade (Shapiro-Wilk)",
    "Amostras pareadas nao normais (Wilcoxon signed-rank)",
    "Correlacao de Pearson (direcao, intensidade e significancia)",
    "Heterocedasticidade em MQO (Breusch-Pagan e erros robustos)",
    "Logit binario (interpretacao de Odds Ratio em dummy)"
  )
)
print(knitr::kable(gabarito_q1, row.names = FALSE))
cat("\n")

# ==============================================================================
# BLOCO Q2: Normalidade em 2024 (alav e ativo)
# Equivalente Stata: swilk alav ativo if ano==2024
# ==============================================================================
cat("======================================================================\n")
cat("QUESTAO 2: TESTE DE NORMALIDADE DE SHAPIRO-WILK (2024, n = 50)\n")
cat("======================================================================\n")

sw_alav     <- shapiro.test(base_2024$alav)
sw_ativo    <- shapiro.test(base_2024$ativo)
sw_ln_ativo <- shapiro.test(base_2024$ln_ativo)  # Conferencia para implicacao

tab_q2 <- data.frame(
  Variavel = c("alav (%)", "ativo (R$ milhoes)"),
  n        = c(nrow(base_2024), nrow(base_2024)),
  Media    = round(c(mean(base_2024$alav), mean(base_2024$ativo)), 2),
  Mediana  = round(c(median(base_2024$alav), median(base_2024$ativo)), 2),
  DP       = round(c(sd(base_2024$alav), sd(base_2024$ativo)), 2),
  W        = round(c(sw_alav$statistic, sw_ativo$statistic), 5),
  p_valor  = signif(c(sw_alav$p.value, sw_ativo$p.value), 5),
  Decisao  = ifelse(c(sw_alav$p.value, sw_ativo$p.value) <= alpha, "Rejeita H0", "Nao rejeita H0")
)
print(knitr::kable(tab_q2, row.names = FALSE))
cat(sprintf(
  "\nConferencia para implicacao metodologica (ln_ativo): W = %.5f | p = %.4f\n\n",
  sw_ln_ativo$statistic, sw_ln_ativo$p.value
))

plot_diag_q2 <- function(df, var, titulo, xlab_txt) {
  x <- df[[var]]
  m <- mean(x)
  s <- sd(x)
  p_hist <- ggplot(df, aes(x = .data[[var]])) +
    geom_histogram(
      aes(y = after_stat(density)),
      bins = 12, fill = "#2C5F8A", color = "white", alpha = 0.80
    ) +
    stat_function(
      fun = dnorm, args = list(mean = m, sd = s),
      color = "#B22222", linewidth = 0.9, linetype = "dashed"
    ) +
    labs(
      title    = paste0("Histograma: ", titulo),
      subtitle = sprintf("Média = %.2f | Mediana = %.2f | DP = %.2f", m, median(x), s),
      x        = xlab_txt,
      y        = "Densidade"
    ) +
    theme_minimal(base_size = 10)
  p_qq <- ggplot(df, aes(sample = .data[[var]])) +
    stat_qq(color = "#2C5F8A", size = 1.8, alpha = 0.85) +
    stat_qq_line(color = "#B22222", linewidth = 0.9) +
    labs(
      title = paste0("Q-Q Normal: ", titulo),
      x     = "Quantis teóricos (Normal)",
      y     = "Quantis amostrais"
    ) +
    theme_minimal(base_size = 10)
  list(hist = p_hist, qq = p_qq)
}

g_alav  <- plot_diag_q2(base_2024, "alav",  "alav (2024)",  "Endividamento (%)")
g_ativo <- plot_diag_q2(base_2024, "ativo", "ativo (2024)", "Ativo total (R$ milhões)")

painel_q2 <- gridExtra::arrangeGrob(
  g_alav$hist, g_alav$qq,
  g_ativo$hist, g_ativo$qq,
  ncol = 2
)
ggsave("fig_Q2_normalidade_2024.png", plot = painel_q2, width = 10, height = 7, dpi = 300, bg = "white")

# ==============================================================================
# BLOCO Q3: Comparacao de alav por Novo Mercado (nm) em 2024 (n = 50)
# Equivalente Stata:
#   swilk alav if ano==2024 & nm==0
#   swilk alav if ano==2024 & nm==1
#   sdtest alav if ano==2024, by(nm)
#   ttest alav if ano==2024, by(nm)
#   ranksum alav if ano==2024, by(nm)
# ==============================================================================
cat("======================================================================\n")
cat("QUESTAO 3: COMPARACAO DE alav POR NOVO MERCADO (nm) EM 2024\n")
cat("======================================================================\n")

g0 <- base_2024$alav[base_2024$nm == 0]
g1 <- base_2024$alav[base_2024$nm == 1]

sw_nm0     <- shapiro.test(g0)
sw_nm1     <- shapiro.test(g1)
f_var      <- var.test(g0, g1)
var_iguais <- f_var$p.value > alpha
teste_t    <- t.test(g0, g1, var.equal = var_iguais)

# Mann-Whitney equivalente ao ranksum do Stata (sem correcao de continuidade)
teste_mw <- wilcox.test(g0, g1, exact = FALSE, correct = FALSE)
n0 <- length(g0); n1 <- length(g1); N_q3 <- n0 + n1
postos <- rank(c(g0, g1), ties.method = "average")
R0 <- sum(postos[1:n0])
E0 <- n0 * (N_q3 + 1) / 2
empates <- table(c(g0, g1))
ajuste_empates <- sum(empates^3 - empates)
var_mw <- (n0 * n1 / 12) * ((N_q3 + 1) - ajuste_empates / (N_q3 * (N_q3 - 1)))
z_mw   <- (R0 - E0) / sqrt(var_mw)
p_mw_z <- 2 * pnorm(abs(z_mw), lower.tail = FALSE)

tab_q3_desc <- data.frame(
  Grupo   = c("Demais segmentos (nm = 0)", "Novo Mercado (nm = 1)"),
  n       = c(n0, n1),
  Media   = round(c(mean(g0), mean(g1)), 4),
  Mediana = round(c(median(g0), median(g1)), 4),
  DP      = round(c(sd(g0), sd(g1)), 4),
  SW_W    = round(c(sw_nm0$statistic, sw_nm1$statistic), 5),
  SW_p    = round(c(sw_nm0$p.value, sw_nm1$p.value), 4)
)
print(knitr::kable(tab_q3_desc, row.names = FALSE))
cat("\n")

tab_q3_testes <- data.frame(
  Teste       = c(
    "Homogeneidade de variancias (F / sdtest)",
    ifelse(var_iguais, "Teste t de Student (variancias iguais)", "Teste t de Welch"),
    "Mann-Whitney (Wilcoxon rank-sum)"
  ),
  Estatistica = c(
    sprintf("F(%d, %d) = %.4f", f_var$parameter[1], f_var$parameter[2], f_var$statistic),
    sprintf("t(%.0f) = %.4f", teste_t$parameter, teste_t$statistic),
    sprintf("z = %.4f (W = %.1f)", z_mw, teste_mw$statistic)
  ),
  p_valor     = round(c(f_var$p.value, teste_t$p.value, p_mw_z), 4),
  Decisao     = ifelse(c(f_var$p.value, teste_t$p.value, p_mw_z) <= alpha, "Rejeita H0", "Nao rejeita H0")
)
print(knitr::kable(tab_q3_testes, row.names = FALSE))
cat("\n")

fig_q3 <- base_2024 |>
  dplyr::mutate(
    grupo_nm = factor(nm, levels = c(0, 1),
                      labels = c("Demais segmentos (nm = 0)", "Novo Mercado (nm = 1)"))
  ) |>
  ggplot(aes(x = grupo_nm, y = alav, fill = grupo_nm)) +
  geom_boxplot(width = 0.45, alpha = 0.70, outlier.shape = NA) +
  geom_jitter(width = 0.10, size = 2, alpha = 0.75, color = "#1F2937") +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3.8, color = "#B22222") +
  scale_fill_manual(values = c("#5B84B1", "#2E8B57")) +
  labs(
    title    = "Endividamento (alav) por segmento de governança em 2024 (n = 50)",
    subtitle = "Losango vermelho: média do grupo | Linha central: mediana",
    x        = NULL,
    y        = "Endividamento (Dívida total / Ativo total, %)"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none")

ggsave("fig_Q3_alav_por_nm_2024.png", plot = fig_q3, width = 7.5, height = 5, dpi = 300, bg = "white")

# ==============================================================================
# BLOCO Q4: Matrizes de Correlacao de Pearson e Spearman (2024, n = 50)
# Equivalente Stata:
#   pwcorr alav ln_ativo tang roa cresc if ano==2024, sig obs
#   spearman alav ln_ativo tang roa cresc if ano==2024, stats(rho p) pw
# ==============================================================================
cat("======================================================================\n")
cat("QUESTAO 4: CORRELACOES DE PEARSON E SPEARMAN (2024, n = 50)\n")
cat("======================================================================\n")

vars_q4      <- c("alav", "ln_ativo", "tang", "roa", "cresc")
mat_q4       <- as.matrix(base_2024[, vars_q4])
cor_pearson  <- Hmisc::rcorr(mat_q4, type = "pearson")
cor_spearman <- Hmisc::rcorr(mat_q4, type = "spearman")

cat("Pearson r:\n");       print(round(cor_pearson$r, 4))
cat("Pearson p-valor:\n"); print(round(cor_pearson$P, 4))
cat("\nSpearman rho:\n");  print(round(cor_spearman$r, 4))
cat("Spearman p-valor:\n");print(round(cor_spearman$P, 4))
cat("\n")

outras <- c("ln_ativo", "tang", "roa", "cresc")
r_p <- cor_pearson$r["alav", outras];  p_p <- cor_pearson$P["alav", outras]
r_s <- cor_spearman$r["alav", outras]; p_s <- cor_spearman$P["alav", outras]

p_tang <- ggplot(base_2024, aes(x = tang, y = alav)) +
  geom_point(color = "#2C5F8A", size = 2.3, alpha = 0.85) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "#B22222", linewidth = 0.9) +
  labs(
    title    = "alav x tang (2024)",
    subtitle = sprintf("Pearson r = %.4f (p = %.4f) | Spearman rho = %.4f (p = %.4f)",
                       r_p["tang"], p_p["tang"], r_s["tang"], p_s["tang"]),
    x        = "Tangibilidade (Imobilizado / Ativo total, %)",
    y        = "Endividamento (Dívida total / Ativo total, %)"
  ) +
  theme_minimal(base_size = 10)

p_roa <- ggplot(base_2024, aes(x = roa, y = alav)) +
  geom_point(color = "#2C5F8A", size = 2.3, alpha = 0.85) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "#B22222", linewidth = 0.9) +
  geom_text(
    data     = dplyr::filter(base_2024, empresa == "CIA03"),
    aes(label = empresa),
    vjust    = 1.6, hjust = 0.8, size = 3.2, fontface = "bold", color = "#B22222"
  ) +
  labs(
    title    = "alav x roa (2024)",
    subtitle = sprintf("Pearson r = %.4f (p = %.4f) | Spearman rho = %.4f (p = %.4f)",
                       r_p["roa"], p_p["roa"], r_s["roa"], p_s["roa"]),
    x        = "Retorno sobre o ativo (ROA, %)",
    y        = "Endividamento (Dívida total / Ativo total, %)"
  ) +
  theme_minimal(base_size = 10)

painel_q4 <- gridExtra::arrangeGrob(p_tang, p_roa, ncol = 2)
ggsave("fig_Q4_correlacoes_alav_2024.png", plot = painel_q4, width = 10, height = 4.6, dpi = 300, bg = "white")

# ==============================================================================
# BLOCO Q5: Regressao Linear Multipla (MQO), Pressupostos e Correcao (2024)
# Equivalente Stata:
#   regress alav ln_ativo tang roa cresc if ano==2024
#   predict res if e(sample), resid; swilk res; estat vif; estat hettest
#   winsor2 alav ln_ativo tang roa cresc, cuts(5 95) suffix(_w)
#   regress alav_w ln_ativo_w tang_w roa_w cresc_w if ano==2024
# ==============================================================================
cat("======================================================================\n")
cat("QUESTAO 5: REGRESSAO LINEAR MULTIPLA (MQO) EM 2024 (n = 50)\n")
cat("======================================================================\n")

mod_q5    <- lm(alav ~ ln_ativo + tang + roa + cresc, data = base_2024)
sum_q5    <- summary(mod_q5)
res_q5    <- residuals(mod_q5)
sw_res_q5 <- shapiro.test(res_q5)
vif_q5    <- car::vif(mod_q5)
ncv_q5    <- car::ncvTest(mod_q5)
bp_q5     <- lmtest::bptest(mod_q5)

print(sum_q5)
print(sw_res_q5)
cat("VIF:\n"); print(round(vif_q5, 4)); cat(sprintf("VIF medio = %.4f\n", mean(vif_q5)))
print(ncv_q5)
print(bp_q5)

# Winsorizacao (quantis type = 2, identico ao _pctile / winsor2 do Stata)
winsorizar <- function(x, p_inf = 0.05, p_sup = 0.95) {
  lim <- as.numeric(quantile(x, probs = c(p_inf, p_sup), type = 2, na.rm = TRUE))
  pmin(pmax(x, lim[1]), lim[2])
}

base_2024_w5 <- base_2024 |>
  dplyr::mutate(dplyr::across(c(alav, ln_ativo, tang, roa, cresc), ~ winsorizar(.x, 0.05, 0.95)))

mod_q5_w5 <- lm(alav ~ ln_ativo + tang + roa + cresc, data = base_2024_w5)
sum_q5_w5 <- summary(mod_q5_w5)
res_q5_w5 <- residuals(mod_q5_w5)
sw_res_w5 <- shapiro.test(res_q5_w5)
vif_w5    <- car::vif(mod_q5_w5)
ncv_w5    <- car::ncvTest(mod_q5_w5)

cat("\n--- MQO Reestimado apos Winsorizacao 5%-95% ---\n")
print(sum_q5_w5)
print(sw_res_w5)
cat(sprintf("VIF medio (W5) = %.4f | ncvTest chi2(1) = %.4f (p = %.4f)\n\n",
            mean(vif_w5), ncv_w5$ChiSquare, ncv_w5$p))

df_res <- data.frame(empresa = base_2024$empresa, ajustado = fitted(mod_q5), residuo = res_q5)

p_qq_res <- ggplot(df_res, aes(sample = residuo)) +
  stat_qq(color = "#2C5F8A", size = 2, alpha = 0.85) +
  stat_qq_line(color = "#B22222", linewidth = 0.9) +
  labs(
    title    = "Q-Q Normal dos Resíduos (MQO Original)",
    subtitle = sprintf("Shapiro-Wilk: W = %.5f | p = %.4f", sw_res_q5$statistic, sw_res_q5$p.value),
    x        = "Quantis teóricos (Normal)",
    y        = "Resíduos amostrais"
  ) +
  theme_minimal(base_size = 10)

p_rvf <- ggplot(df_res, aes(x = ajustado, y = residuo)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#B22222", linewidth = 0.8) +
  geom_point(color = "#2C5F8A", size = 2, alpha = 0.85) +
  geom_text(
    data     = dplyr::filter(df_res, abs(residuo) > 25),
    aes(label = empresa),
    vjust    = -0.8, size = 3.2, fontface = "bold", color = "#B22222"
  ) +
  labs(
    title    = "Resíduos vs. Valores Ajustados (rvfplot)",
    subtitle = sprintf("BP / Cook-Weisberg (ncvTest): chi2(1) = %.4f | p = %.4f", ncv_q5$ChiSquare, ncv_q5$p),
    x        = "Valores ajustados de alav (%)",
    y        = "Resíduos (p.p.)"
  ) +
  theme_minimal(base_size = 10)

painel_q5 <- gridExtra::arrangeGrob(p_qq_res, p_rvf, ncol = 2)
ggsave("fig_Q5_diagnostico_mqo_2024.png", plot = painel_q5, width = 10, height = 4.6, dpi = 300, bg = "white")

p_qq_depois <- ggplot(data.frame(r = res_q5_w5), aes(sample = r)) +
  stat_qq(color = "#2E8B57", size = 2, alpha = 0.85) +
  stat_qq_line(color = "#B22222", linewidth = 0.9) +
  labs(
    title    = "Q-Q Resíduos: MQO Winsorizado (5%-95%)",
    subtitle = sprintf("Shapiro-Wilk: W = %.5f | p = %.4f", sw_res_w5$statistic, sw_res_w5$p.value),
    x        = "Quantis teóricos (Normal)",
    y        = "Resíduos amostrais"
  ) +
  theme_minimal(base_size = 10)

painel_q5_w <- gridExtra::arrangeGrob(p_qq_res, p_qq_depois, ncol = 2)
ggsave("fig_Q5_comparacao_winsor_2024.png", plot = painel_q5_w, width = 10, height = 4.6, dpi = 300, bg = "white")

# ==============================================================================
# BLOCO Q6: Regressao Logistica Binaria (Logit) - 2020 a 2024 (N = 250)
# Equivalente Stata:
#   logit debent ln_ativo alav nm roa
#   logit debent ln_ativo alav nm roa, or
#   estat classification
# ==============================================================================
cat("======================================================================\n")
cat("QUESTAO 6: REGRESSAO LOGISTICA BINARIA (LOGIT, 2020-2024, N = 250)\n")
cat("======================================================================\n")

mod_q6    <- glm(debent ~ ln_ativo + alav + nm + roa, data = base, family = binomial(link = "logit"))
sum_q6    <- summary(mod_q6)
ll_nulo   <- -mod_q6$null.deviance / 2
ll_modelo <- as.numeric(logLik(mod_q6))
lr_chi2   <- mod_q6$null.deviance - mod_q6$deviance
gl_lr     <- mod_q6$df.null - mod_q6$df.residual
p_lr      <- pchisq(lr_chi2, df = gl_lr, lower.tail = FALSE)
pseudo_r2 <- 1 - (ll_modelo / ll_nulo)

print(sum_q6)
cat(sprintf("LR chi2(%d) = %.4f | p = %.4e | Pseudo R2 (McFadden) = %.4f\n\n",
            gl_lr, lr_chi2, p_lr, pseudo_r2))

coefs_q6 <- sum_q6$coefficients
ic_wald  <- confint.default(mod_q6, level = 0.95)
tab_q6_or <- data.frame(
  Variavel   = rownames(coefs_q6),
  Coef_Logit = round(coefs_q6[, 1], 4),
  EP         = round(coefs_q6[, 2], 4),
  z          = round(coefs_q6[, 3], 4),
  p_valor    = round(coefs_q6[, 4], 4),
  OR         = round(exp(coefs_q6[, 1]), 4),
  IC95_Inf   = round(exp(ic_wald[, 1]), 4),
  IC95_Sup   = round(exp(ic_wald[, 2]), 4),
  Var_Odds_p = round((exp(coefs_q6[, 1]) - 1) * 100, 2)
)
print(knitr::kable(tab_q6_or, row.names = FALSE))

prob_q6 <- fitted(mod_q6)
pred_q6 <- ifelse(prob_q6 >= 0.5, 1L, 0L)
VP <- sum(base$debent == 1 & pred_q6 == 1)
FN <- sum(base$debent == 1 & pred_q6 == 0)
VN <- sum(base$debent == 0 & pred_q6 == 0)
FP <- sum(base$debent == 0 & pred_q6 == 1)
n_tot <- nrow(base)

EGM            <- (VP + VN) / n_tot
sensitividade  <- VP / (VP + FN)
especificidade <- VN / (VN + FP)

cat(sprintf(
  "\nClassificacao (cutoff = 0,5): VP = %d | FN = %d | VN = %d | FP = %d\nEGM = %.2f%% | Sensitividade = %.2f%% | Especificidade = %.2f%%\n\n",
  VP, FN, VN, FP, EGM * 100, sensitividade * 100, especificidade * 100
))

df_q6_plot <- data.frame(
  obs  = factor(base$debent, levels = c(0, 1),
                labels = c("Não emitiu (0)", "Emitiu debêntures (1)")),
  prob = prob_q6
)
p_prob <- ggplot(df_q6_plot, aes(x = prob, fill = obs)) +
  geom_histogram(bins = 20, position = "identity", alpha = 0.60, color = "white") +
  geom_vline(xintercept = 0.5, linetype = "dashed", color = "#B22222", linewidth = 0.9) +
  scale_fill_manual(values = c("#5B84B1", "#2E8B57")) +
  labs(
    title    = "Probabilidades Estimadas pelo Logit (2020-2024)",
    subtitle = "Linha tracejada vermelha: cutoff = 0,50",
    x        = "Probabilidade estimada P(debent = 1)",
    y        = "Frequência (empresa-ano)",
    fill     = "Observado"
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")

df_cm <- data.frame(
  Observado = factor(c("Emitiu (1)", "Emitiu (1)", "Não emitiu (0)", "Não emitiu (0)"),
                     levels = c("Não emitiu (0)", "Emitiu (1)")),
  Previsto  = factor(c("Prev. 1", "Prev. 0", "Prev. 1", "Prev. 0"),
                     levels = c("Prev. 1", "Prev. 0")),
  Rotulo    = c(
    sprintf("VP = %d\n(Sens. %.1f%%)", VP, sensitividade * 100),
    sprintf("FN = %d", FN),
    sprintf("FP = %d", FP),
    sprintf("VN = %d\n(Espec. %.1f%%)", VN, especificidade * 100)
  ),
  Acerto    = c("Acerto", "Erro", "Erro", "Acerto")
)
p_cm <- ggplot(df_cm, aes(x = Previsto, y = Observado, fill = Acerto)) +
  geom_tile(color = "white", linewidth = 1.2, alpha = 0.85) +
  geom_text(aes(label = Rotulo), size = 3.8, fontface = "bold", color = "#111827") +
  scale_fill_manual(values = c("Acerto" = "#A7D7C5", "Erro" = "#F4B6B6")) +
  labs(
    title    = "Matriz de Confusão (cutoff = 0,50)",
    subtitle = sprintf("EGM = %.2f%% | N = %d", EGM * 100, n_tot),
    x        = "Classificação prevista",
    y        = "Evento observado"
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "none")

painel_q6 <- gridExtra::arrangeGrob(p_prob, p_cm, ncol = 2)
ggsave("fig_Q6_logit_classificacao.png", plot = painel_q6, width = 10, height = 4.6, dpi = 300, bg = "white")

# ==============================================================================
# BLOCO Q7: Modelos de Dados em Painel (2020-2024, n = 50, T = 5, N = 250)
# Equivalente Stata:
#   xtset id ano; regress ...; xtreg ..., fe; xtreg ..., re
#   xttest0; hausman fe re; xtserial alav ln_ativo tang roa cresc
# ==============================================================================
cat("======================================================================\n")
cat("QUESTAO 7: REGRESSAO COM DADOS EM PAINEL (2020-2024, N = 250)\n")
cat("======================================================================\n")

form_q7  <- alav ~ ln_ativo + tang + roa + cresc
mod_pool <- plm::plm(form_q7, data = pdata, model = "pooling")
mod_ef   <- plm::plm(form_q7, data = pdata, model = "within")
mod_ea   <- plm::plm(form_q7, data = pdata, model = "random", random.method = "swar")

teste_chow       <- plm::pFtest(mod_ef, mod_pool)
teste_bp_lm      <- plm::plmtest(mod_pool, type = "bp")
teste_hausman    <- plm::phtest(mod_ef, mod_ea)
teste_wooldridge <- plm::pwfdtest(form_q7, data = pdata, h0 = "fe")

mod_escolhido  <- if (teste_hausman$p.value <= alpha) mod_ef else mod_ea
nome_escolhido <- if (teste_hausman$p.value <= alpha) "Efeitos Fixos (EF)" else "Efeitos Aleatorios (EA)"
vcov_cl        <- plm::vcovHC(mod_escolhido, method = "arellano", type = "HC1", cluster = "group")
res_cl         <- lmtest::coeftest(mod_escolhido, vcov. = vcov_cl)

print(teste_chow)
print(teste_bp_lm)
print(teste_hausman)
print(teste_wooldridge)
cat(sprintf("\n--- Modelo escolhido (%s) com EP cluster-robust (id) ---\n", nome_escolhido))
print(res_cl)

c_pool <- summary(mod_pool)$coefficients
c_ef   <- summary(mod_ef)$coefficients
c_ea   <- summary(mod_ea)$coefficients
vars   <- c("ln_ativo", "tang", "roa", "cresc")

extrair_ic <- function(mat_coef, modelo_nome) {
  data.frame(
    Variavel = vars,
    Modelo   = modelo_nome,
    Est      = mat_coef[vars, 1],
    EP       = mat_coef[vars, 2]
  ) |>
    dplyr::mutate(IC_inf = Est - 1.96 * EP, IC_sup = Est + 1.96 * EP)
}

df_coef_plot <- dplyr::bind_rows(
  extrair_ic(c_pool, "Pooled (MQO)"),
  extrair_ic(c_ef,   "Efeitos Fixos (EF)"),
  extrair_ic(c_ea,   "Efeitos Aleatórios (EA)")
) |>
  dplyr::mutate(
    Modelo   = factor(Modelo, levels = c("Pooled (MQO)", "Efeitos Fixos (EF)", "Efeitos Aleatórios (EA)")),
    Variavel = factor(Variavel, levels = rev(vars))
  )

p_coefs <- ggplot(df_coef_plot, aes(x = Est, y = Variavel, color = Modelo)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#6B7280", linewidth = 0.7) +
  geom_point(position = position_dodge(width = 0.5), size = 2.4) +
  geom_errorbar(
    aes(xmin = IC_inf, xmax = IC_sup),
    orientation = "y",
    position    = position_dodge(width = 0.5),
    width       = 0.22,
    linewidth   = 0.7
  ) +
  scale_color_manual(values = c("#6B7280", "#B22222", "#2C5F8A")) +
  labs(
    title    = "Coeficientes Estimados e IC 95% (Painel 2020-2024)",
    subtitle = "Comparação entre Pooled, EF e EA",
    x        = "Estimativa do coeficiente (p.p. em alav)",
    y        = NULL,
    color    = "Modelo"
  ) +
  theme_minimal(base_size = 10) +
  theme(legend.position = "bottom")

p_roa_painel <- ggplot(base, aes(x = roa, y = alav)) +
  geom_point(color = "#2C5F8A", size = 1.9, alpha = 0.65) +
  geom_smooth(method = "lm", formula = y ~ x, se = TRUE, color = "#B22222", linewidth = 0.9) +
  labs(
    title    = "Endividamento (alav) vs. Rentabilidade (roa), 2020-2024",
    subtitle = sprintf("Modelo EA: coef. de roa = %.4f (p < 0,0001)", res_cl["roa", 1]),
    x        = "Retorno sobre o ativo (ROA, %)",
    y        = "Endividamento (Dívida total / Ativo total, %)"
  ) +
  theme_minimal(base_size = 10)

painel_q7 <- gridExtra::arrangeGrob(p_coefs, p_roa_painel, ncol = 2)
ggsave("fig_Q7_painel_comparacao_roa.png", plot = painel_q7, width = 10.5, height = 4.8, dpi = 300, bg = "white")

cat("\n======================================================================\n")
cat("EXECUCAO COMPLETA FINALIZADA SEM ERROS.\n")
cat("Figuras geradas na pasta de trabalho:\n")
cat("  1. fig_Q2_normalidade_2024.png\n")
cat("  2. fig_Q3_alav_por_nm_2024.png\n")
cat("  3. fig_Q4_correlacoes_alav_2024.png\n")
cat("  4. fig_Q5_diagnostico_mqo_2024.png\n")
cat("  5. fig_Q5_comparacao_winsor_2024.png\n")
cat("  6. fig_Q6_logit_classificacao.png\n")
cat("  7. fig_Q7_painel_comparacao_roa.png\n")
cat("======================================================================\n")
