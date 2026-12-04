speed_curve <- data.frame(
  temp = temp_pred,
  
  mean = apply(
    weev_speed_draws,
    2,
    mean
  ),
  
  median = apply(
    weev_speed_draws,
    2,
    median
  ),
  
  lower = apply(
    weev_speed_draws,
    2,
    quantile,
    0.025
  ),
  
  upper = apply(
    weev_speed_draws,
    2,
    quantile,
    0.975
  )
)

thermal_draws <- fit_speed_weev$draws(
  variables = c(
    "Topt",
    "Tmin",
    "Tmax"
  ),
  format = "data.frame"
)

Topt_q <- quantile(
  thermal_draws$Topt,
  c(0.025, 0.5, 0.975)
)

Tmin_q <- quantile(
  thermal_draws$Tmin,
  c(0.025, 0.5, 0.975)
)

Tmax_q <- quantile(
  thermal_draws$Tmax,
  c(0.025, 0.5, 0.975)
)

Topt_q
Tmin_q
Tmax_q

ggplot(
  speed_curve,
  aes(
    x = temp,
    y = median
  )
) +
  
  # Raw observations
  geom_point(
    data = weev_speed_dat,
    aes(
      x = loc_temp,
      y = speed
    ),
    inherit.aes = FALSE,
    alpha = 0.4
  ) +
  
  # 95% credible interval around TPC
  geom_ribbon(
    aes(
      ymin = lower,
      ymax = upper
    ),
    alpha = 0.2
  ) +
  
  # Median fitted TPC
  geom_line(
    linewidth = 1
  ) +
  # Topt
  geom_vline(
    xintercept = Topt_q[2],
    linetype = 2,
    linewidth = 1
  ) +
  
  # Tmin
  geom_vline(
    xintercept = Tmin_q[2],
    linetype = 3
  ) +
  
  # Tmax
  geom_vline(
    xintercept = Tmax_q[2],
    linetype = 3
  ) +
  
  theme_classic() +
  
  labs(
    x = "Temperature (°C)",
    y = "Speed (cm/s)",
    title = "Thermal performance curve"
  )
