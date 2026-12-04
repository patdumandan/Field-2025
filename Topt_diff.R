
# Original Topt
ws_Topt_original <- apply(
  ws_overall_draws,
  1,
  function(x) ws_temp_pred[which.max(x)]
)

# Functional Topt
ws_Topt_functional <- apply(
  ws_func_overall_draws,
  1,
  function(x) ws_temp_pred[which.max(x)]
)

ws_delta_Topt <-
  ws_Topt_functional -
  ws_Topt_original

quantile(
  ws_Topt_original,
  c(0.025, 0.5, 0.975)
)

quantile(
  ws_Topt_functional,
  c(0.025, 0.5, 0.975)
)

quantile(
  ws_delta_Topt,
  c(0.025, 0.5, 0.975)
)
mean(ws_delta_Topt < 0)

#empids

# Original Topt
emp_Topt_original <- apply(
  emp_overall_draws,
  1,
  function(x) emp_temp_pred[which.max(x)]
)

# Functional Topt
emp_Topt_functional <- apply(
  emp_func_overall_draws,
  1,
  function(x) emp_temp_pred[which.max(x)]
)

emp_delta_Topt <-
  emp_Topt_functional -
  emp_Topt_original

quantile(
  emp_Topt_original,
  c(0.025, 0.5, 0.975)
)

quantile(
  emp_Topt_functional,
  c(0.025, 0.5, 0.975)
)

quantile(
  emp_delta_Topt,
  c(0.025, 0.5, 0.975)
)
mean(emp_delta_Topt < 0)

emp_margin <-
  emp_CTmax_mean -
  median(emp_Topt_original)

median(emp_delta_Topt)
