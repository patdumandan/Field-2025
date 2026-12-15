library(dplyr)
library(tidyr)
library(ggplot2)


ws_hot_pars=fit_move_ws$draws(variables = c("Tmove", "khot"),
                              format = "data.frame")

# note:Tmove[2] = Thot
# calculate hot-response curve for every posterior draw

quantile(ws_Thot,c(0.025, 0.5, 0.975))
ws_CTmax_mean

ws_hot_draws=lapply(seq_len(nrow(ws_hot_pars)),function(i) {
    data.frame(draw = i,temp = ws_temp_pred,
      
      hot_response = plogis(ws_hot_pars$khot[i] *
          (ws_hot_pars$`Tmove[2]`[i] - ws_temp_pred)))
  })%>%bind_rows()

ws_hot_curve=ws_hot_draws%>%group_by(temp) %>%
  summarise(
    median = median(hot_response),
    lower = quantile(hot_response, 0.025),
    upper = quantile(hot_response, 0.975),
    .groups = "drop")

#FUNCTIONAL PROBABILITY

ws_CTmax_mean= 42.55
ws_CTmax_sd= 4.09

ws_CT_curve=data.frame(temp = ws_temp_pred,
                       CT_functional = 1 - pnorm(ws_temp_pred,
                                                 mean = ws_CTmax_mean,
                                                 sd = ws_CTmax_sd))

ws_compare_hot=ws_hot_curve %>%
  select(temp,hot_response = median)%>%
  left_join(ws_CT_curve,by = "temp")%>%
  pivot_longer(
    cols = c(hot_response,CT_functional),
    names_to = "component",values_to = "probability")%>%
  mutate(component = recode(component,hot_response = "Hot-side movement response",
      CT_functional = "CTmax functional probability"))

ggplot(ws_compare_hot,aes(x = temp,y = probability,colour = component))+
  geom_line(linewidth = 1.2)+geom_hline(yintercept = 0.5,linetype = 2,
    colour = "grey")+theme_classic() +scale_y_continuous(limits = c(0, 1))+
  labs(
    x = "Temperature (°C)",
    y = "Response",
    colour = NULL,
    title = "hot-side response")

ws_Thot <- ws_hot_pars$`Tmove[2]`

