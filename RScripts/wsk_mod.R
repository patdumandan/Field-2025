require(cmdstanr)
require(dplyr)
require(tidyr)
require(ggplot2)
require(stringr)
require(lubridate)

source("C:\\pdumandanSLU\\PatD-SLU\\SLU\\TEMPNET\\2025\\Field-2025\\curve_functions.R")

filepath = "C:\\pdumandanSLU\\PatD-SLU\\SLU\\TEMPNET\\2025\\Field-2025"

filename = paste(filepath, '\\ecophys_dat','.csv', sep = '')

ecophys_dat=read.csv(filename,header=T, sep=",")

ws_dat_kobb=ecophys_dat%>%
  filter(Taxon=="wolf_spider",area=="low arctic",
         !is.na(loc_temp),
         !is.na(Distance_cm),
         !is.na(movement),
         !is.na(Time_sec))%>%
  mutate(indiv_ID=as.integer(as.factor(Sample_ID)))

wsk_speed_dat=ws_dat_kobb %>%
  filter(movement == 1,!is.na(speed),speed > 0)%>%
  mutate(ID_factor = factor(indiv_ID),ID_stan = as.integer(ID_factor),
         speed_scaled=speed/max(speed, na.rm=T))%>%
  filter(!is.na(weight_z))

wsk_temp_pred <- seq(
  min(ws_dat_kobb$loc_temp),
  max(ws_dat_kobb$loc_temp),
  length.out = 200)

wsk_movedata_stan=list(
  N = nrow(ws_dat_kobb),
  temp = ws_dat_kobb$loc_temp,
  moved = ws_dat_kobb$movement,
  ID = ws_dat_kobb$indiv_ID,
  N_speed = nrow(wsk_speed_dat),
  temp_speed = wsk_speed_dat$loc_temp,
  speed = wsk_speed_dat$speed,
  ID_speed = wsk_speed_dat$indiv_ID,
  N_ID = length(unique(ws_dat_kobb$indiv_ID)),
  N_pred = length(wsk_temp_pred),
  temp_pred = wsk_temp_pred)

wsk_speeddata_stan=list(
  N = nrow(wsk_speed_dat),
  temp = wsk_speed_dat$loc_temp,
  speed = wsk_speed_dat$speed_scaled,
  N_ID = nlevels(wsk_speed_dat$ID_factor),
  ID = wsk_speed_dat$ID_stan,
  N_pred = length(wsk_temp_pred),
  weight=wsk_speed_dat$weight_z,
  temp_pred = wsk_temp_pred)

#tpc_mod_ws=cmdstan_model("flex_tpc.stan")
speed_mod=cmdstan_model("speed_mod.stan") #speed model
move_mod=cmdstan_model("movement_mod.stan") #movement model

fit_move_wsk=move_mod$sample(
  data = wsk_movedata_stan,
  chains = 4,iter_warmup = 500,
  iter_sampling = 2000,seed = 123,
  adapt_delta = 0.95)

#fit_move_wsk$save_object("kobb_move_spiders.rds")

fit_speed_wsk=speed_mod$sample(
  data = wsk_speeddata_stan, chains = 4,
  iter_warmup = 500,iter_sampling = 2000,seed = 123,
  adapt_delta = 0.95)

#fit_speed_wsk$save_object("kobb_speed_spiders.rds")

fit_speed_wsk$diagnostic_summary()
fit_move_wsk$diagnostic_summary()

fit_speed_wsk$summary(
  variables = c(
    "Topt",
    "Tmin",
    "Tmax",
    "alpha",
    "beta",
    "rmax",
    "cv",
    "b_weight"))

fit_move_wsk=readRDS("C:\\pdumandanSLU\\PatD-SLU\\SLU\\TEMPNET\\2025\\Field-2025\\kobb_move_spiders.RDS")
fit_speed_wsk=readRDS("C:\\pdumandanSLU\\PatD-SLU\\SLU\\TEMPNET\\2025\\Field-2025\\kobb_speed_spiders.RDS")

#MOVEMENT####

wsk_movement_draws=fit_move_wsk$draws(variables = "movement_pred",format = "matrix")

wsk_movement_curve=summarise_curve(wsk_movement_draws,wsk_temp_pred)

wsk_movement_lines=posterior_lines(wsk_movement_draws,wsk_temp_pred,n_draws = n_draw_lines)

wsk_move_pars=fit_move_wsk$draws(variables = c("pmax", "Tmove", "kcold", "khot"),
                                 format = "data.frame")

wsk_movement_Topt=apply(wsk_movement_draws,1, function(x) {wsk_temp_pred[which.max(x)]})

wsk_movement_Topt_quants=quantile(wsk_movement_Topt,c(0.025,0.5,0.975))

#SPEED####
wsk_speed_draws=fit_speed_wsk$draws(variables = "speed_pred",format = "matrix")

wsk_speed_draws_orig=wsk_speed_draws*max(wsk_speed_dat$speed)

wsk_speed_curve=summarise_curve(wsk_speed_draws,wsk_temp_pred)

wsk_speed_lines=posterior_lines(wsk_speed_draws,wsk_temp_pred,n_draws = n_draw_lines)

wsk_speed_pars=fit_speed_wsk$draws(variables=c("Topt","Tmin", "Tmax", "alpha", 
                                               "beta", "rmax", "cv"),
                                   format = "data.frame")%>%
  mutate(rmax_orig=rmax*max(wsk_speed_dat$speed))

#OVERALL PERFORMANCE

wsk_n_joint= min(nrow(wsk_movement_draws),nrow(wsk_speed_draws_orig))

wsk_move_ids <- sample(seq_len(nrow(wsk_movement_draws)),wsk_n_joint,replace = FALSE)

wsk_speed_ids <- sample(seq_len(nrow(wsk_speed_draws_orig)),wsk_n_joint,replace = FALSE)

wsk_movement_joint <-wsk_movement_draws[wsk_move_ids,,drop = FALSE]

wsk_speed_joint <-wsk_speed_draws_orig[wsk_speed_ids,,drop = FALSE]

wsk_overall_draws=wsk_movement_joint*wsk_speed_joint

wsk_overall_curve<-summarise_curve(wsk_overall_draws,wsk_temp_pred)

wsk_overall_lines<-posterior_lines(wsk_overall_draws,wsk_temp_pred,n_draws = n_draw_lines)

wsk_overall_Topt <- apply(wsk_overall_draws,1,function(x) {wsk_temp_pred[which.max(x)]})
quantile(wsk_overall_Topt, probs=c(0.025,0.5, 0.975))

# Posterior medians
wsk_Topt_med=median(wsk_overall_Topt)
wsk_Tmin_med=median(wsk_speed_pars$Tmin)
wsk_Tmax_med=median(wsk_speed_pars$Tmax)

#alpha
wsk_alpha_med=median(wsk_speed_pars$alpha)
quantile(wsk_speed_pars$alpha,c(0.025,0.5,0.975))

#beta
wsk_beta_med=median(wsk_speed_pars$beta)
quantile(wsk_speed_pars$beta,c(0.025,0.5,0.975))

wsk_p_overall <- ggplot()+geom_line(data =wsk_overall_lines,aes(x = temp,y = value,group = draw),
                                    alpha = 0.06,linewidth = 0.3) +
  geom_ribbon(data = wsk_overall_curve,aes(x = temp,ymin = lower,ymax = upper),
              alpha = 0.2) +geom_line(data = wsk_overall_curve,
                                      aes( x = temp,y = median),linewidth = 1.1)+
  geom_point(data =ws_dat_kobb,aes(x = loc_temp,y = if_else(movement == 0, 0, speed)), 
             alpha = 0.4) + theme_classic()+ggtitle("wolf spiders (Kobb only)")+
  geom_vline(xintercept=wsk_Topt_med, lty=2, col="black", lwd=1)+
  geom_vline(xintercept=wsk_Tmin_med, lty=2, col="grey", lwd=1)+
  geom_vline(xintercept=wsk_Tmax_med, lty=2, col="grey", lwd=1)+
  annotate( "text", x = Inf,y = Inf,
            label = paste0("\u03b1 = ", round(wsk_alpha_med, 3),
                           "\n\u03b2 = ", round(wsk_beta_med, 3)),
            hjust = 2.5,vjust = 1.2)+labs(x = "Temperature (°C)",
                                          y = "overall performance")

wsk_p_overall
