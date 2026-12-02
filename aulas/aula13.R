require(tidyverse)

data(UScereal, package = "MASS")

mod_normal_identidade <- glm(
  calories ~ protein + fat + sodium + fibre + carbo + sugars + potassium,
  family = gaussian(link = "identity"),
  data = UScereal
)

mod_normal_log <- glm(
  calories ~ protein + fat + sodium + fibre + carbo + sugars + potassium,
  family = gaussian(link = "log"),
  data = UScereal
)

mod_normal_inversa <- glm(
  calories ~ protein + fat + sodium + fibre + carbo + sugars + potassium,
  family = gaussian(link = "inverse"),
  data = UScereal
)

mod_gama_log <- glm(
  calories ~ protein + fat + sodium + fibre + carbo + sugars + potassium,
  family = Gamma(link = "log"),
  data = UScereal
)

mod_gama_inversa <- glm(
  calories ~ protein + fat + sodium + fibre + carbo + sugars + potassium,
  family = Gamma(link = "inverse"),
  data = UScereal
)

mod_gama_identidade <- glm(
  calories ~ protein + fat + sodium + fibre + carbo + sugars + potassium,
  family = Gamma(link = "identity"),
  data = UScereal
)

mod_ig_1mu2 <- glm(
  calories ~ protein + fat + sodium + fibre + carbo + sugars + potassium,
  family = inverse.gaussian(link = "1/mu^2"),
  data = UScereal
)

mod_ig_inversa <- glm(
  calories ~ protein + fat + sodium + fibre + carbo + sugars + potassium,
  family = inverse.gaussian(link = "inverse"),
  data = UScereal
)

mod_ig_identidade <- glm(
  calories ~ protein + fat + sodium + fibre + carbo + sugars + potassium,
  family = inverse.gaussian(link = "identity"),
  data = UScereal
)

mod_ig_log <- glm(
  calories ~ protein + fat + sodium + fibre + carbo + sugars + potassium,
  family = inverse.gaussian(link = "log"),
  data = UScereal
)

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


# Escolhido modelo Inverse Gaussian com ligação identidade
drop1(mod_ig_identidade, test = "Chisq")

car::vif(mod_ig_identidade)


# Modelo sem Fibra
mod_ig_identidade2 <- glm(
  calories ~ protein + fat + sodium + carbo + sugars + potassium,
  family = inverse.gaussian(link = "identity"),
  data = UScereal
)

drop1(mod_ig_identidade2, test = "Chisq")

# Modelo sem Fibra e Potássio
mod_ig_identidade3 <- glm(
  calories ~ protein + fat + sodium + carbo + sugars,
  family = inverse.gaussian(link = "identity"),
  data = UScereal
)

drop1(mod_ig_identidade3, test = "Chisq")

AIC(mod_ig_identidade, mod_ig_identidade3)

BIC(mod_ig_identidade, mod_ig_identidade3)

lmtest::lrtest(mod_ig_identidade3, mod_ig_identidade)

par(mfrow = c(2, 2))
plot(mod_ig_identidade3)
par(mfrow = c(1, 1))

dados_graficos <- mod_ig_identidade3$data |>
  mutate(
    residuos = dados_diagnostico$residuos_deviance
  ) |>
  select(residuos, protein, fat, sodium, carbo, sugars) |>
  pivot_longer(
    cols = -residuos,
    names_to = "preditor",
    values_to = "valor"
  )

ggplot(dados_graficos, aes(x = valor, y = residuos)) +
  geom_point() +
  geom_smooth(method = "loess", se = FALSE, color = "red") +
  geom_hline(yintercept = 0, linetype = 2) +
  facet_wrap(~preditor, scales = "free_x") +
  labs(
    x = "Valores dos preditores",
    y = "Resíduos de deviance",
    title = "Resíduos de deviance versus preditores"
  ) +
  theme_minimal()


# Vamos tentar incluir termos quadráticos para ver se melhora o modelo

# carbo ao quadrado
mod_ig_carbo2 <- glm(
  calories ~ protein + fat + sodium + carbo + I(carbo^2) + sugars,
  family = inverse.gaussian(link = "identity"),
  data = UScereal
)

# fat ao quadrado
mod_ig_fat2 <- glm(
  calories ~ protein + fat + I(fat^2) + sodium + carbo + sugars,
  family = inverse.gaussian(link = "identity"),
  data = UScereal
)

# Ambos ao quadrado
mod_ig_dois2 <- glm(
  calories ~ protein + fat + I(fat^2) + sodium + carbo + I(carbo^2) + sugars,
  family = inverse.gaussian(link = "identity"),
  data = UScereal
)

AIC(
  mod_ig_identidade3,
  mod_ig_carbo2,
  mod_ig_fat2,
  mod_ig_dois2
)

BIC(
  mod_ig_identidade3,
  mod_ig_carbo2,
  mod_ig_fat2,
  mod_ig_dois2
)

lmtest::lrtest(mod_ig_identidade3, mod_ig_carbo2)
lmtest::lrtest(mod_ig_identidade3, mod_ig_fat2)
lmtest::lrtest(mod_ig_identidade3, mod_ig_dois2)

par(mfrow = c(2, 2))
plot(mod_ig_fat2)
par(mfrow = c(1, 1))

hnp::hnp(mod_ig_fat2, sim = 999, print.on = T, paint.out = T)
