# ---------------------------------------------------------------------
# 0. Pacotes e configurações
# ---------------------------------------------------------------------
pacotes <- c("tidyverse", "readxl", "writexl", "ggstatsplot", "wesanderson",
             "patchwork", "broom")
faltando <- setdiff(pacotes, rownames(installed.packages()))
if (length(faltando) > 0) {
  stop("Instale os pacotes: install.packages(c(",
       paste0('"', faltando, '"', collapse = ", "), "))")
}
invisible(lapply(pacotes, library, character.only = TRUE))

DESLOC <- "Alagoas"

# Variáveis na ordem da lista (i)-(xii) do texto; planilhas e variante de aplicação (a variante cuja frequência é
# modelada). Atenção: em cli2PS ("te") e NAS ("consonantal") a variante de
# aplicação NÃO é a mais frequente.
spec <- tribble(
  ~var,     ~arquivo,      ~aplic,
  "ART",    "ART.xlsx",    "ausência",
  "pro2PS", "pro2PS.xlsx", "você",
  "cli2PS", "cli2PS.xlsx", "te",
  "pos2PS", "pos2PS.xlsx", "seu",
  "pro1PP", "pro1PP.xlsx", "a gente",
  "pos1PP", "pos1PP.xlsx", "nosso",
  "pos3P",  "pos3P.xlsx",  "dele",
  "CV3PP",  "CV3PP.xlsx",  "redundante",
  "REG",    "REG.xlsx",    "para",
  "NAS",    "NAS.xlsx",    "consonantal",
  "LAT",    "LAT.xlsx",    "lateral palatal",
  "LOC",    "LOC.xlsx",    "em"
)
variaveis <- spec$var

# ---------------------------------------------------------------------
# 1. Leitura e preparo dos dados
# ---------------------------------------------------------------------
ler_variavel <- function(arquivo, var) {
  d <- read_excel(arquivo) %>% filter(deslocamento == DESLOC)
  if (var == "NAS") d <- d %>% filter(VD != "-")      # NAS: descarta "-"
  # exclui as falas dos documentadores (trilhas "DOC..."); só NAS e LAT têm a
  # coluna "trilha" (nas demais planilhas as falas dos documentadores já foram
  # retiradas)
  if ("trilha" %in% names(d)) d <- d %>% filter(!str_detect(as.character(trilha), "^DOC"))
  d
}
dados_tokens <- map2(spec$arquivo, spec$var, ler_variavel) %>% set_names(spec$var)

# Falantes (12): covariáveis constantes dentro do falante
falantes <- dados_tokens$ART %>%
  distinct(informante, tempo, genero, idade, integracao)
stopifnot(nrow(falantes) == n_distinct(falantes$informante))
cat("Falantes:", nrow(falantes), "\n")

# ---------------------------------------------------------------------
# 2. Figura 1 - Distribuição percentual das variantes
# ---------------------------------------------------------------------
# NAS (n = 1099) e LAT (n = 589) já saem sem as trilhas "DOC" (ver seção 1).
tema_grande <- theme(
  text = element_text(size = 18),
  plot.title = element_text(size = 22, face = "bold", hjust = 0.5),
  legend.title = element_text(size = 18),
  legend.text = element_text(size = 16)
)

pizza <- function(d, nome) {
  d <- d %>% mutate(across(where(is.character), as.factor))
  ggpiestats(
    data = d, x = VD, digits.perc = 1L, legend.title = nome,
    package = "wesanderson", palette = "Royal1",
    messages = FALSE, bf.message = FALSE, label = "both",
    results.subtitle = FALSE
  ) +
    labs(title = nome) +
    theme(plot.background = element_rect(color = "black", linewidth = 1)) +
    tema_grande
}

graficos_pizza <- imap(dados_tokens, pizza)[variaveis]
grafico_final <- wrap_plots(graficos_pizza, ncol = 3)
grafico_final

ggsave("graficos_combinados.png", grafico_final,
       width = 14, height = 16, dpi = 300)

# Contagens e percentuais globais (conferência com a seção 4 do texto)
resumo_global <- imap_dfr(dados_tokens, function(d, v) {
  d %>% count(VD) %>% mutate(var = v, pct = round(100 * n / sum(n), 1))
}) %>% select(var, VD, n, pct)
print(resumo_global, n = Inf)

# ---------------------------------------------------------------------
# 3. Frequência individual de uso da variante de aplicação
#    freq = (A / T) x 100, A = ocorrências da variante de aplicação,
#    T = total de ocorrências da variável no falante
# ---------------------------------------------------------------------
taxa_por_falante <- function(d, var, aplic) {
  d %>%
    group_by(informante) %>%
    summarise(aplic_n = sum(VD == aplic), total = n(), .groups = "drop") %>%
    mutate(var = var, taxa = aplic_n / total * 100)
}

taxas_long <- pmap_dfr(spec, function(var, arquivo, aplic) {
  taxa_por_falante(dados_tokens[[var]], var, aplic)
})

taxas_wide <- taxas_long %>%
  select(informante, var, taxa) %>%
  pivot_wider(names_from = var, values_from = taxa)

# Falantes sem nenhuma ocorrência de uma variável ficam com NA
dados1_NA <- falantes %>%
  left_join(taxas_wide, by = "informante") %>%
  select(informante, tempo, genero, idade, integracao, all_of(variaveis)) %>%
  arrange(informante)

# Falantes sem ocorrências da variável são mantidos com frequência 0. Esse 0
# significa "não fez uso da variável" (nenhuma ocorrência), e não 0% de uso
# da variante de aplicação.
dados1 <- dados1_NA %>% mutate(across(all_of(variaveis), ~ replace_na(.x, 0)))

# Falantes sem dados em cada variável
print(colSums(is.na(dados1_NA[, variaveis])))

# Número de ocorrências por falante (falantes com ao menos uma ocorrência)
resumo_n <- taxas_long %>%
  group_by(var) %>%
  summarise(falantes = n(), min = min(total), mediana = median(total),
            max = max(total), .groups = "drop") %>%
  arrange(match(var, variaveis))
print(resumo_n)

write_xlsx(dados1,    "dados1.xlsx")      # NA -> 0 (como no script original)
write_xlsx(dados1_NA, "dados1_NA.xlsx")   # ausentes preservados como NA

# ---------------------------------------------------------------------
# 4. Modelos de regressão logística fracionária (quase-binomial), tabelas e
#    Figura 2
#    logit(Y) = b0 + b1*tempo_final + b2*genero_masculino + b3*integracao
#    Y = proporção individual de uso da variante de aplicação (0 a 1)
#    Coeficientes em log-odds; exp(b) = razão de chances (RC)
# ---------------------------------------------------------------------
preparar <- function(d) {
  d %>%
    mutate(
      tempo  = factor(tempo, levels = c("início", "final")),
      genero = relevel(factor(genero), ref = "feminino"),
      idade      = idade - median(idade, na.rm = TRUE),
      integracao = integracao - median(integracao, na.rm = TRUE)  # mediana = 12,5
    )
}
dados_modelo <- preparar(dados1) %>% mutate(across(all_of(variaveis), ~ .x / 100))

ajustar <- function(v, d, formula_rhs = "tempo + genero + integracao") {
  glm(as.formula(paste(v, "~", formula_rhs)), data = d, family = quasibinomial)
}
modelos <- map(set_names(variaveis), ~ ajustar(.x, dados_modelo))

coefs <- imap_dfr(modelos, ~ tidy(.x) %>% mutate(var = .y)) %>%
  mutate(RC = exp(estimate))
# percentual predito para o grupo de referência (intercepto em probabilidade)
pred_ref <- coefs %>% filter(term == "(Intercept)") %>%
  transmute(var, pct_referencia = round(100 * plogis(estimate), 1))
print(pred_ref)

# Correção de Holm para os 36 coeficientes (12 modelos x 3 preditores)
coefs_pred <- coefs %>% filter(term != "(Intercept)") %>%
  mutate(p_holm = p.adjust(p.value, method = "holm"))
print(coefs_pred %>% mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf)
cat("\nCoeficientes com p < 0,05 (nominal):",
    sum(coefs_pred$p.value < 0.05), " | após Holm:",
    sum(coefs_pred$p_holm < 0.05), "\n")

# Tabela de coeficientes: os valores de p vêm da distribuição t (dispersão
# estimada), como no texto. Não usar tab_model()/plot_model() do sjPlot aqui:
# para glm quase-binomial eles usam a aproximação normal (z), o que gera
# asteriscos que não coincidem com os valores de p do texto.
tabela_coef <- coefs %>%
  mutate(across(c(estimate, std.error, statistic, p.value, RC), ~ round(.x, 3)))
print(tabela_coef, n = Inf)

# Figura 2 - gráficos de coeficientes (log-odds), com IC de 95% e asteriscos
# calculados pela distribuição t (gl residuais = 8)
rotulos <- c("(Intercept)" = "(Intercepto)", "tempofinal" = "tempo [final]",
             "generomasculino" = "gênero [masculino]", "integracao" = "integração")
grafico_coef <- function(m, titulo) {
  d <- tidy(m) %>%
    mutate(
      gl = df.residual(m),
      lo = estimate - qt(0.975, gl) * std.error,
      hi = estimate + qt(0.975, gl) * std.error,
      sig = case_when(p.value < 0.001 ~ "***", p.value < 0.01 ~ "**",
                      p.value < 0.05 ~ "*", TRUE ~ ""),
      term = factor(term, levels = rev(names(rotulos))),
      sentido = ifelse(estimate >= 0, "positivo", "negativo")
    )
  ggplot(d, aes(x = estimate, y = term, color = sentido)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "grey40") +
    geom_errorbar(aes(xmin = lo, xmax = hi), orientation = "y", width = 0.15) +
    geom_point(size = 2) +
    geom_text(aes(label = paste0(round(estimate, 2), sig)), vjust = -0.9, size = 3) +
    scale_color_manual(values = c(positivo = "#377EB8", negativo = "#E41A1C"),
                       guide = "none") +
    scale_y_discrete(labels = rotulos) +
    labs(title = titulo, x = "Log-odds (IC de 95%)", y = NULL) +
    theme_gray(base_size = 10)
}
graficos_coef <- map(variaveis, ~ grafico_coef(modelos[[.x]], .x))
painel <- wrap_plots(graficos_coef, ncol = 3)
painel
ggsave("painel_modelos_3x4.png", painel,
       width = 30, height = 40, units = "cm", dpi = 600)

# ---------------------------------------------------------------------
# 5. Análises complementares (sensibilidade e diagnóstico)
# ---------------------------------------------------------------------

# 5.1 Tempo no curso x idade (motivo de a idade sair do modelo principal)
falantes_c <- falantes %>% mutate(tempo_final = as.integer(tempo == "final"))
cat("\nr (tempo final x idade):",
    round(cor(falantes_c$tempo_final, falantes_c$idade), 2), "\n")
print(falantes %>% group_by(tempo) %>%
        summarise(idade_min = min(idade), idade_max = max(idade),
                  integracao_min = min(integracao),
                  integracao_max = max(integracao)))

# 5.2 Sensibilidade: modelos com idade (tempo + gênero + idade + integração)
modelos_idade <- map(set_names(variaveis),
                     ~ ajustar(.x, dados_modelo,
                               "tempo + genero + idade + integracao"))
coefs_idade <- imap_dfr(modelos_idade, ~ tidy(.x) %>% mutate(var = .y)) %>%
  filter(term != "(Intercept)") %>%
  mutate(p_holm = p.adjust(p.value, method = "holm"))   # 48 coeficientes
print(coefs_idade %>% filter(p.value < 0.1) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf)

# 5.3 Sensibilidade: sem os falantes que não produziram a variável, modelo
#     binomial (quase) ponderado pelo número de ocorrências de cada falante
cov_c <- preparar(falantes)
glm_ponderado <- map(set_names(variaveis), function(v) {
  d <- taxas_long %>% filter(var == v) %>% left_join(cov_c, by = "informante")
  tryCatch(
    glm(cbind(aplic_n, total - aplic_n) ~ tempo + genero + integracao,
        family = quasibinomial, data = d),
    error = function(e) NULL
  )
})
coefs_pond <- imap_dfr(glm_ponderado, function(m, v) {
  if (is.null(m)) return(NULL)
  tidy(m) %>% mutate(var = v, n_falantes = nobs(m))
}) %>% filter(term != "(Intercept)")
print(coefs_pond %>% filter(p.value < 0.1) %>%
        mutate(across(where(is.numeric), ~ round(.x, 3))), n = Inf)
# Obs.: pos1PP (33 de 34 ocorrências = nosso) e cli2PS/pos2PS (1 a 2 e 1 a 10
# ocorrências por falante) não têm variação suficiente: estimativas instáveis
# ou inestimáveis (quase-separação). Em pos1PP, os coeficientes do modelo
# principal decorrem dos dois falantes sem ocorrências (ambos masculinos, tempo
# final), mantidos com frequência 0.
print(taxas_long %>% filter(var == "pos1PP") %>% select(informante, aplic_n, total))

# 5.4 Exportar
write_xlsx(
  list(
    resumo_global = resumo_global,
    ocorrencias_por_falante = resumo_n,
    percentual_referencia = pred_ref,
    coeficientes_modelo_principal = coefs,
    coeficientes_com_holm = coefs_pred,
    sensibilidade_com_idade = coefs_idade,
    sensibilidade_ponderado_sem_ausentes = coefs_pond
  ),
  "resultados_revisao.xlsx"
)
