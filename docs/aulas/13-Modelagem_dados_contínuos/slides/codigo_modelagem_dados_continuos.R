# ============================================================
# MODELOS LINEARES GENERALIZADOS PARA DADOS de CONTÍNUOS
# Modelagem de calorias de cereais americanos.
# Base: MASS::UScereal | Resposta: calories
# ============================================================

# PACOTES
library(tidyverse)
library(patchwork) # para manipulação de alguns gráficos

data(UScereal, package = "MASS")

# Traduzindo as variáveis para português
dados <- UScereal |>
  dplyr::transmute(
    calorias = calories,
    proteina = protein, # em gramas
    gordura = fat, # em miligramas
    sodio = sodium, # em gramas
    fibra = fibre, # em gramas
    carbo = carbo, # em gramas
    acucar = sugars, # em gramas
    potassio = potassium # em gramas
  )

# 1. INSPEÇÃO INICIAL ----------------------------------------

dim(dados) # 65 observações e oito variáveis
str(dados)

# Medidas descritivas
resumo <- dados |>
  summarise(
    across(
      everything(),
      list(
        n = ~ sum(!is.na(.x)),
        media = ~ mean(.x, na.rm = TRUE),
        mediana = ~ median(.x, na.rm = TRUE),
        dp = ~ sd(.x, na.rm = TRUE),
        q1 = ~ quantile(.x, 0.25, na.rm = TRUE),
        q3 = ~ quantile(.x, 0.75, na.rm = TRUE),
        minimo = ~ min(.x, na.rm = TRUE),
        maximo = ~ max(.x, na.rm = TRUE),
        cv = ~ 100 * sd(.x, na.rm = TRUE) / mean(.x, na.rm = TRUE)
      ),
      .names = "{.col}_{.fn}"
    )
  ) |>
  tidyr::pivot_longer(
    everything(),
    names_to = c("variavel", ".value"),
    names_pattern = "(.+)_(mediana|media|n|dp|q1|q3|minimo|maximo|cv)"
  )

resumo

# Gráfico da variável resposta: calorias
# Histograma
p1 <- dados |>
  ggplot(aes(x = calorias)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 15,
    fill = "#36A477",
    color = "#F7FBF8",
    linewidth = 0.7,
    alpha = 0.95
  ) +
  geom_density(
    color = "#145A43",
    linewidth = 1.3
  ) +
  geom_vline(
    xintercept = mean(dados$calorias),
    color = "#A5C957",
    linewidth = 1.2,
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = median(dados$calorias),
    color = "#174735",
    linewidth = 1.2,
    linetype = "dotted"
  ) +
  annotate(
    "text",
    x = mean(dados$calorias),
    y = Inf,
    label = "Média",
    color = "#729B32",
    vjust = 1.5,
    hjust = -0.1,
    fontface = "bold"
  ) +
  annotate(
    "text",
    x = median(dados$calorias),
    y = Inf,
    label = "Mediana",
    color = "#174735",
    vjust = 3,
    hjust = 1.1,
    fontface = "bold"
  ) +
  scale_x_continuous(
    breaks = seq(0, 500, by = 50),
    limits = c(0, 500),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    title = "Distribuição do conteúdo calórico dos cereais",
    subtitle = "Média e mediana da variável resposta",
    x = NULL,
    y = "Densidade"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16,
      color = "#174735"
    ),
    plot.subtitle = element_text(
      color = "#668575",
      size = 11
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(
      color = "#E7F0E9",
      linewidth = 0.4
    ),
    axis.text = element_text(color = "#526B5D"),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )
# Boxplot
p2 <- dados |>
  ggplot(aes(x = calorias, y = 0)) +
  stat_boxplot(
    geom = "errorbar",
    width = 0.25,
    color = "#28664D",
    linewidth = 0.8
  ) +
  geom_boxplot(
    fill = "#B8E0C2",
    color = "#28664D",
    linewidth = 0.8,
    width = 0.5,
    outlier.color = "#145A43",
    outlier.fill = "#36A477",
    outlier.size = 2.5
  ) +
  scale_x_continuous(
    breaks = seq(0, 500, by = 50),
    limits = c(0, 500),
    expand = expansion(mult = c(0, 0.02))
  ) +
  labs(
    x = "Calorias",
    y = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.x = element_text(color = "#526B5D"),
    axis.title.x = element_text(
      face = "bold",
      color = "#174735"
    ),
    panel.grid.major.x = element_line(
      color = "#E7F0E9",
      linewidth = 0.4
    ),
    panel.grid = element_blank()
  )
# Combinando histograma e boxplot
p1 / p2 + plot_layout(heights = c(4, 0.8))

# Criar os painéis individuais
paineis <- names(dados |> dplyr::select(-calorias)) |>
  purrr::map(criar_painel)

# Organizar os painéis em três colunas
wrap_plots(
  paineis,
  ncol = 3
) +
  plot_annotation(
    title = "Distribuição das características nutricionais",
    subtitle = "Histogramas, curvas de densidade e boxplots",
    theme = theme(
      plot.title = element_text(
        face = "bold",
        size = 17,
        color = "#174735"
      ),
      plot.subtitle = element_text(
        color = "#668575",
        size = 11
      )
    )
  )


# Relação entre calorias e os preditores
dados |>
  tidyr::pivot_longer(
    cols = -calorias,
    names_to = "preditor",
    values_to = "valor"
  ) |>
  ggplot(aes(x = valor, y = calorias)) +
  geom_point(
    color = "#36A477",
    alpha = 0.75,
    size = 2
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    color = "#145A43",
    fill = "#B8E0C2",
    alpha = 0.35,
    linewidth = 1.1
  ) +
  facet_wrap(
    ~preditor,
    scales = "free_x",
    ncol = 3
  ) +
  labs(
    title = "Calorias em função das características nutricionais",
    subtitle = "A linha representa uma suavização LOESS exploratória",
    x = "Valor do preditor",
    y = "Calorias"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16,
      color = "#174735"
    ),
    plot.subtitle = element_text(
      color = "#668575",
      size = 11
    ),
    strip.text = element_text(
      face = "bold",
      color = "#174735"
    ),
    axis.text = element_text(color = "#526B5D"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(
      color = "#E7F0E9",
      linewidth = 0.4
    )
  )


# Correlação entre as variáveis
correlacoes <- dados |>
  dplyr::select(-calorias) |>
  cor(use = "pairwise.complete.obs") |>
  as.data.frame() |>
  tibble::rownames_to_column("variavel1") |>
  pivot_longer(
    cols = -variavel1,
    names_to = "variavel2",
    values_to = "correlacao"
  )

ggplot(correlacoes, aes(x = variavel1, y = variavel2, fill = correlacao)) +
  geom_tile(color = "white", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%.2f", correlacao)), size = 3.5) +
  scale_fill_gradient2(
    low = "#D1495B",
    mid = "white",
    high = "#2A788E",
    midpoint = 0,
    limits = c(-1, 1)
  ) +
  coord_equal() +
  labs(
    title = "Matriz de correlação das variáveis",
    x = NULL,
    y = NULL,
    fill = "Correlação"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

# Fibra e potássio tem alta correlação entre si e com proteína

# 2. AJUSTE DOS MODELOS COMPLETOS ----------------------------

mod_normal_identidade <- glm(
  calorias ~ proteina + gordura + sodio + fibra + carbo + acucar + potassio,
  family = gaussian(link = "identity"),
  data = dados
)

mod_normal_log <- glm(
  calorias ~ proteina + gordura + sodio + fibra + carbo + acucar + potassio,
  family = gaussian(link = "log"),
  data = dados
)

mod_normal_inversa <- glm(
  calorias ~ proteina + gordura + sodio + fibra + carbo + acucar + potassio,
  family = gaussian(link = "inverse"),
  data = dados
)

mod_gama_log <- glm(
  calorias ~ proteina + gordura + sodio + fibra + carbo + acucar + potassio,
  family = Gamma(link = "log"),
  data = dados
)

mod_gama_inversa <- glm(
  calorias ~ proteina + gordura + sodio + fibra + carbo + acucar + potassio,
  family = Gamma(link = "inverse"),
  data = dados
)

mod_gama_identidade <- glm(
  calorias ~ proteina + gordura + sodio + fibra + carbo + acucar + potassio,
  family = Gamma(link = "identity"),
  data = dados
)

mod_ig_1mu2 <- glm(
  calorias ~ proteina + gordura + sodio + fibra + carbo + acucar + potassio,
  family = inverse.gaussian(link = "1/mu^2"),
  data = dados
)

mod_ig_inversa <- glm(
  calorias ~ proteina + gordura + sodio + fibra + carbo + acucar + potassio,
  family = inverse.gaussian(link = "inverse"),
  data = dados
)

mod_ig_identidade <- glm(
  calorias ~ proteina + gordura + sodio + fibra + carbo + acucar + potassio,
  family = inverse.gaussian(link = "identity"),
  data = dados
)

mod_ig_log <- glm(
  calorias ~ proteina + gordura + sodio + fibra + carbo + acucar + potassio,
  family = inverse.gaussian(link = "log"),
  data = dados
)


# 3. COMPARAÇÃO DOS MODELOS --------------------------

AIC(
  mod_normal_identidade,
  mod_normal_log,
  mod_normal_inversa,
  mod_gama_log,
  mod_gama_inversa,
  mod_gama_identidade,
  mod_ig_1mu2,
  mod_ig_inversa,
  mod_ig_identidade,
  mod_ig_log
)
BIC(
  mod_normal_identidade,
  mod_normal_log,
  mod_normal_inversa,
  mod_gama_log,
  mod_gama_inversa,
  mod_gama_identidade,
  mod_ig_1mu2,
  mod_ig_inversa,
  mod_ig_identidade,
  mod_ig_log
)

# Escolhido o modelo Inverse Gaussian com ligação identidade

# 4. SELEÇÃO DE VARIÁVEIS ------------------------------------

## 4.1 Testes de retirada individual das variáveis

drop1(mod_ig_identidade, test = "Chisq")

car::vif(mod_ig_identidade)
# VIF indica que as variáveis potaśsio e fibra apresetnam forte redundância de informação

# Modelo sem Fibra
mod_ig_identidade2 <- glm(
  calorias ~ proteina + gordura + sodio + carbo + acucar + potassio,
  family = inverse.gaussian(link = "identity"),
  data = dados
)

drop1(mod_ig_identidade2, test = "Chisq")

# Modelo sem Fibra e Potássio
mod_ig_identidade3 <- glm(
  calorias ~ proteina + gordura + sodio + carbo + acucar,
  family = inverse.gaussian(link = "identity"),
  data = dados
)

drop1(mod_ig_identidade3, test = "Chisq")

AIC(mod_ig_identidade, mod_ig_identidade3)

BIC(mod_ig_identidade, mod_ig_identidade3)

## 4.2 Comparação do modelo completo com o reduzido
lmtest::lrtest(mod_ig_identidade3, mod_ig_identidade)

# Ficamos com o modelo mod_ig_identidade3

# 5. ANÁLISE DE RESÍDUOS -------------------------------------

par(mfrow = c(2, 2))
plot(mod_ig_identidade3)
par(mfrow = c(1, 1))


# Observação 47 é a mais discrepante

## 5.3 Envelope simulado meio-normal

set.seed(123)
hnp::hnp(mod_ig_identidade3, sim = 999, print.on = T, paint.out = T)


# O gráfico de resíduos vs valores ajustados está ruim
# Vamos analisar o gráfico dos resíduos vs variáveis explicativas para
# ver se podemos melhorar o ajuste

# Construir a base para os gráficos
dados_residuos <- mod_ig_identidade3$model |>
  mutate(
    residuo_pearson = residuals(
      mod_ig_identidade3,
      type = "pearson"
    )
  ) |>
  tidyr::pivot_longer(
    cols = c(proteina, gordura, sodio, carbo, acucar),
    names_to = "variavel",
    values_to = "valor"
  )

# Gráficos dos resíduos versus variáveis explicativas
ggplot(
  dados_residuos,
  aes(x = valor, y = residuo_pearson)
) +
  geom_hline(
    yintercept = 0,
    color = "#174735",
    linetype = "dashed",
    linewidth = 0.8
  ) +
  geom_point(
    color = "#36A477",
    alpha = 0.75,
    size = 2.2
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    color = "#145A43",
    fill = "#B8E0C2",
    alpha = 0.35,
    linewidth = 1
  ) +
  facet_wrap(
    ~variavel,
    scales = "free_x",
    ncol = 3
  ) +
  labs(
    title = "Resíduos de Pearson versus variáveis explicativas",
    subtitle = "Modelo Inversa Gaussiana com ligação identidade",
    x = "Valor da variável explicativa",
    y = "Resíduos de Pearson"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16,
      color = "#174735"
    ),
    plot.subtitle = element_text(
      color = "#668575",
      size = 11
    ),
    strip.text = element_text(
      face = "bold",
      color = "#174735"
    ),
    axis.text = element_text(color = "#526B5D"),
    axis.title = element_text(color = "#174735"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(
      color = "#E7F0E9",
      linewidth = 0.4
    )
  )

# Vamos tentar incluir termos quadráticos em carbo e gordura
# para ver se melhora o ajuste do modelo

# 6. REAJUSTE DO MODELO  -------------------------------------

# carbo ao quadrado
mod_ig_carbo2 <- glm(
  calorias ~ proteina + gordura + sodio + carbo + I(carbo^2) + acucar,
  family = inverse.gaussian(link = "identity"),
  data = dados
)

# gordura ao quadrado
mod_ig_gordura2 <- glm(
  calorias ~ proteina + gordura + I(gordura^2) + sodio + carbo + acucar,
  family = inverse.gaussian(link = "identity"),
  data = dados
)

# ambos ao quadrado
mod_ig_ambos2 <- glm(
  calorias ~ proteina +
    gordura +
    I(gordura^2) +
    sodio +
    carbo +
    I(carbo^2) +
    acucar,
  family = inverse.gaussian(link = "identity"),
  data = dados
)

AIC(
  mod_ig_identidade3,
  mod_ig_carbo2,
  mod_ig_gordura2,
  mod_ig_ambos2
)

BIC(
  mod_ig_identidade3,
  mod_ig_carbo2,
  mod_ig_gordura2,
  mod_ig_ambos2
)

lmtest::lrtest(mod_ig_identidade3, mod_ig_carbo2)
lmtest::lrtest(mod_ig_identidade3, mod_ig_gordura2)
lmtest::lrtest(mod_ig_identidade3, mod_ig_ambos2)

# O modelo com apenas de gordura^2 melhora o modelo e tem menor BIC
drop1(mod_ig_ambos2, test = "Chisq")
drop1(mod_ig_gordura2, test = "Chisq")

# inclusão de ambos melhora o modelo. vamos manter.

# 6.1 Análise dos resíduos

par(mfrow = c(2, 2))
plot(mod_ig_gordura2)
par(mfrow = c(1, 1))

set.seed(123)
hnp::hnp(mod_ig_gordura2, sim = 999, print.on = T, paint.out = T)

# Gráficos mais elegantes com ggplot2
modelo <- mod_ig_gordura2

diagnosticos <- tibble(
  ajustados = fitted(modelo),
  residuos_pearson = residuals(modelo, type = "pearson"),
  residuos_deviance = residuals(modelo, type = "deviance"),
  leverage = hatvalues(modelo),
  cooks = cooks.distance(modelo),
  observacao = seq_len(nobs(modelo))
) |>
  mutate(
    raiz_residuos = sqrt(abs(residuos_pearson)),
    influencia = cooks > 4 / nobs(modelo)
  )

## 6.1 Resídos de pearson versus valores ajustados
ggplot(
  diagnosticos,
  aes(x = ajustados, y = residuos_pearson)
) +
  geom_point(
    color = "#36A477",
    alpha = 0.8,
    size = 2.5
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    color = "#145A43",
    fill = "#B8E0C2",
    alpha = 0.35,
    linewidth = 1
  ) +
  geom_hline(
    yintercept = 0,
    color = "#174735",
    linetype = "dashed",
    linewidth = 0.7
  ) +
  labs(
    title = "Resíduos versus ajustados",
    x = "Valores ajustados",
    y = "Resíduos de Pearson"
  ) +
  theme_minimal(base_size = 12)

## 6.2 Gráfico de escala-localização
ggplot(
  diagnosticos,
  aes(x = ajustados, y = raiz_residuos)
) +
  geom_point(
    color = "#36A477",
    alpha = 0.8,
    size = 2.5
  ) +
  geom_smooth(
    method = "loess",
    formula = y ~ x,
    color = "#145A43",
    fill = "#B8E0C2",
    alpha = 0.35,
    linewidth = 1
  ) +
  labs(
    title = "Escala-localização",
    x = "Valores ajustados",
    y = expression(sqrt("|Resíduos de Pearson|"))
  ) +
  theme_minimal(base_size = 12)

# 6.2 Distância de Cook
dados_cook <- tibble(
  observacao = seq_along(cooks.distance(mod_ig_identidade3)),
  cook = cooks.distance(mod_ig_identidade3)
) |>
  mutate(
    influencia = cook > 4 / nrow(dados)
  )

ggplot(dados_cook, aes(x = observacao, y = cook)) +
  geom_col(
    aes(fill = influencia),
    width = 0.75,
    alpha = 0.9
  ) +
  geom_hline(
    yintercept = 4 / nrow(dados),
    color = "#145A43",
    linetype = "dashed",
    linewidth = 1
  ) +
  geom_text(
    data = dados_cook |> filter(influencia),
    aes(label = observacao),
    color = "#174735",
    vjust = -0.5,
    size = 3.5
  ) +
  scale_fill_manual(
    values = c(
      "FALSE" = "#B8E0C2",
      "TRUE" = "#36A477"
    ),
    labels = c(
      "FALSE" = "Abaixo do limite",
      "TRUE" = "Acima do limite"
    )
  ) +
  labs(
    title = "Distância de Cook",
    subtitle = paste0(
      "Modelo Inversa Gaussiana | Limite de referência = ",
      round(4 / nrow(dados), 3)
    ),
    x = "Observação",
    y = "Distância de Cook",
    fill = NULL
  ) +
  scale_x_continuous(
    breaks = seq(0, nrow(dados), by = 5)
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold",
      size = 16,
      color = "#174735"
    ),
    plot.subtitle = element_text(color = "#668575"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "#E7F0E9"),
    legend.position = "bottom"
  )

# 6.4 Envelope simulado meio-normal
# Organizar os dados do envelope
set.seed(123)
envelope <- hnp::hnp(mod_ig_gordura2, sim = 999, print.on = T, paint.out = T)

dados_hnp <- tibble(
  quantis = envelope$x,
  inferior = as.numeric(envelope$lower),
  mediana = as.numeric(envelope$median),
  superior = as.numeric(envelope$upper),
  observado = as.numeric(envelope$residuals)
) |>
  mutate(
    fora = observado < inferior | observado > superior
  )

# Gráfico
ggplot(dados_hnp, aes(x = quantis)) +

  # Região do envelope simulado
  geom_ribbon(
    aes(ymin = inferior, ymax = superior),
    fill = "#B8E0C2",
    alpha = 0.65
  ) +

  # Mediana das simulações
  geom_line(
    aes(y = mediana),
    color = "#145A43",
    linewidth = 1,
    linetype = "dashed"
  ) +

  # Resíduos observados
  geom_point(
    aes(y = observado, color = fora),
    size = 2.5,
    alpha = 0.85
  ) +

  scale_color_manual(
    values = c(
      "FALSE" = "#36A477",
      "TRUE" = "#174735"
    ),
    labels = c(
      "FALSE" = "Dentro do envelope",
      "TRUE" = "Fora do envelope"
    )
  ) +

  labs(
    title = "Envelope simulado de resíduos",
    subtitle = "Modelo Inversa Gaussiana | 999 simulações",
    x = "Quantis teóricos",
    y = "Resíduos ordenados",
    color = NULL
  ) +

  theme_minimal(base_size = 13) +

  theme(
    plot.title = element_text(
      face = "bold",
      size = 16,
      color = "#174735"
    ),
    plot.subtitle = element_text(
      color = "#668575",
      size = 11
    ),
    axis.text = element_text(color = "#526B5D"),
    axis.title = element_text(color = "#174735"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(
      color = "#E7F0E9",
      linewidth = 0.4
    ),
    legend.position = "bottom"
  )


# 7. MODELO FINAL E INTERPRETAÇÃO ----------------------------
# Modelo final: modelo Inverse Gaussian com ligação identidade
# Fórmula: calorias ~ proteina + gordura + I(gordura^2) + sodio + carbo + acucar

summary(mod_ig_gordura2)
confint(mod_ig_gordura2)

cbind(
  Beta = coef((mod_ig_gordura2)),
  IC95_inferior = exp(confint(mod_ig_gordura2))[, 1],
  IC95_superior = exp(confint(mod_ig_gordura2))[, 2]
)

# Variável	  Beta	  Interpretação
# Proteína	  4,2353	Um aumento de 1 g de proteína está associado a um aumento médio de aproximadamente 4,24 kcal, mantendo os demais preditores constantes.
# Gordura	    4,2339	O coeficiente linear da gordura é positivo, mas sua interpretação deve considerar o termo quadrático.
# Gordura²	  0,8575	Indica curvatura positiva: a associação entre gordura e calorias aumenta à medida que aumenta o teor de gordura.
# Sódio	      0,0221	Um aumento de 1 mg de sódio está associado a um aumento médio de aproximadamente 0,022 kcal, mantendo as demais variáveis constantes.
# Carboidrato	4,0155	Um aumento de 1 g de carboidrato está associado a um aumento médio de aproximadamente 4,02 kcal.
# Açúcar	    4,2085	Um aumento de 1 g de açúcar está associado a um aumento médio de aproximadamente 4,21 kcal.

# 8. CLASSIFICAÇÃO  DE NOVA OBSERVAÇÕES ----------------------

# Novo cereal
novo_cereal <- data.frame(
  proteina = 3,
  gordura = 2,
  sodio = 150,
  carbo = 25,
  acucar = 8
)

# Calorias estimadas
predict(
  mod_ig_gordura2,
  newdata = novo_cereal,
  type = "response"
)
