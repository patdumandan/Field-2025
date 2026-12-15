ggplot(sym_dat_wc, aes(x = Temp_new, y = ROC)) +
  geom_jitter(width = 0.3, alpha = 0.4) +
  geom_smooth(method = "lm", se = TRUE) +
  theme_classic() +
  xlab("Temperature (°C)") +
  ylab("Relative weight change") +
  geom_hline(yintercept = 1, linetype = "dashed") +
  ggtitle("Temperature dependence of larval growth")

library(tidyverse)

individual_growth <- sym_dat_weight%>%
  filter(!is.na(value))%>%
  group_by(ID, House, Cold.Warm, Temp_new)%>%
  summarise(growth_rate = coef(lm(value ~ time))[2], #get sloope
            .groups = "drop")

ggplot(individual_growth,
       aes(x = Temp_new, y = growth_rate))+
  geom_jitter(width = 0.3, height = 0, alpha = 0.6)+
  geom_smooth(method = "loess", se = TRUE)+
  theme_classic()+
  labs(
    x = "temperature",
    y = "growth rate (weight/observation period)",
    title = "Sympistis larval growth")

individual_growth <- sym_dat_weight %>%
  filter(!is.na(value),
         value > 0) %>%
  group_by(ID, House, Cold.Warm, Temp_new) %>%
  summarise(
    growth_rate = coef(lm(log(value) ~ time))[2],
    .groups = "drop"
  )

ggplot(individual_growth,
       aes(x = Temp_new, y = growth_rate)) +
  geom_jitter(width = 0.25, alpha = 0.6) +
  geom_smooth(
    method = "lm",
    formula = y ~ poly(x, 2),
    se = TRUE
  ) +
  theme_classic() +
  labs(
    x = "Temperature",
    y = "Relative growth",
    title = "Sympistis larval growth")
