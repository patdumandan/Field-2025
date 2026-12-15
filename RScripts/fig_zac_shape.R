#Fig1a: Topt values
#Fig1b and c: asymmetry and breadth
get_Topt=function(draws, temp_pred) {apply(draws, 1, function(x) {
    temp_pred[which.max(x)]})}

cran_overall_Topt <- get_Topt(cran_overall_draws, cran_temp_pred)
mus_overall_Topt <- get_Topt(mus_func_overall_draws, mus_temp_pred)
mos_overall_Topt <- get_Topt(mos_func_overall_draws, mos_temp_pred)
ws_overall_Topt <- get_Topt(ws_func_overall_draws, ws_temp_pred)
emp_overall_Topt <- get_Topt(emp_func_overall_draws, emp_temp_pred)

zac_topt=bind_rows(
  tibble(taxon = "craneflies", Topt = cran_overall_Topt),
  tibble(taxon = "muscids", Topt = mus_overall_Topt),
  tibble(taxon = "mosquitoes", Topt = mos_overall_Topt),
  tibble(taxon = "wolf spiders", Topt = ws_overall_Topt),
  tibble(taxon = "empids", Topt = emp_overall_Topt))%>%
  group_by(taxon)%>%
  summarise(median = median(Topt),
            lower = quantile(Topt, 0.025),
            upper = quantile(Topt, 0.975),.groups = "drop")

zacp_topt=ggplot(zac_topt,aes(x = median,y = reorder(taxon, median))) +
  geom_errorbar(aes(xmin = lower, xmax = upper),orientation = "y",
    width = 0.15,linewidth = 0.8)+
  geom_point(size = 3.5)+labs(x = expression(T[opt]~(degree*C)),y = NULL)+
  theme_classic(base_size = 14)+ggtitle("thermal optimum")

#ALPHA IS SYMMETRY
#BETA IS BREADTH
#relbreadth
zac_shape_draws=bind_rows(
  tibble(taxon = "muscids",site = "ZAC",
         alpha = mus_overall_func_alpha,beta = mus_func_relbreadth),
  tibble(taxon = "mosquitoes",site = "ZAC",
         alpha = mos_overall_func_alpha,beta = mos_func_relbreadth),
  tibble(taxon = "wolf spiders",site = "ZAC",
         alpha = ws_overall_func_alpha,beta = ws_func_relbreadth),
  tibble(taxon = "empids",site = "ZAC",
         alpha = emp_overall_func_alpha,beta = emp_func_relbreadth),
  tibble(taxon = "craneflies",site = "ZAC",
         alpha = cran_speed_pars$alpha, beta = cran_speed_pars$beta))

zac_shapes=zac_shape_draws%>%
  pivot_longer(cols = c(alpha, beta),names_to = "parameter",
    values_to = "Value")%>%group_by(taxon, site, parameter)%>%
  summarise(
    median = median(Value, na.rm = TRUE),
    lower = quantile(Value, 0.025, na.rm = TRUE),
    upper = quantile(Value, 0.975, na.rm = TRUE),
    .groups = "drop")

pd=position_dodge(width = 0.5)

zac_alpha=zac_shapes%>%filter(parameter== "alpha")%>%
  ggplot(aes(x = median, y = taxon))+
  geom_vline(xintercept = 0.5,linetype = "dashed",colour = "grey50") +
  geom_errorbar(aes(xmin = lower, xmax = upper),orientation = "y",
    width = 0.15,linewidth = 0.8,position = pd)+
  geom_point(size = 3.5,position = pd) +
  scale_x_continuous(limits = c(0, 1),breaks = seq(0, 1, 0.25)) +
  labs(x = expression("asymmetry (" * alpha * ")"),y = NULL) +
  theme_classic(base_size = 14)+theme(legend.position = "top")+
  ggtitle("asymmetry")

zac_alpha

zac_beta=zac_shapes%>%filter(parameter== "beta")%>%
  ggplot(aes(x = median, y = taxon))+
  geom_vline(xintercept = 0.5,linetype = "dashed",colour = "grey50") +
  geom_errorbar(aes(xmin = lower, xmax = upper),orientation = "y",
                width = 0.15,linewidth = 0.8,position = pd)+
  geom_point(size = 3.5,position = pd) +
  scale_x_continuous(limits = c(0, 1),breaks = seq(0, 1, 0.25)) +
  labs(x = expression("breath(" * beta * ")"),y = NULL) +
  theme_classic(base_size = 14)+theme(legend.position = "top")+
  ggtitle("breadth")

zac_beta

zacps=ggarrange(zacp_topt, zac_alpha, zac_beta, ncol=3)

annotate_figure(zacps, top=text_grob("Zackenberg", face="bold", size=18))
