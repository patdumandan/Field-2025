require(cmdstanr)
require(dplyr)
require(tidyr)
require(ggplot2)
require(stringr)
require(lubridate)

file_path = "C:\\pdumandanSLU\\PatD-SLU\\SLU\\TEMPNET\\2025\\Field-2025\\raw_data\\ecophysiology"
airtemp_name=paste(file_path, '\\air temperature 2 m - 60 min sample_10.17897_G5WS-0W04_data','.txt', sep = '')
airtemp_raw_dat=read.csv(airtemp_name, header=T, sep='\t',  stringsAsFactors = F)

colnames(airtemp_raw_dat)[3]="Temp"
airtemp_raw_dat$Date=as.Date(airtemp_raw_dat$Date)

airtemp_raw_dat[airtemp_raw_dat==-9999]=NA

airtemp_dat_summer= airtemp_raw_dat %>%
  filter(Quality.Flag != "missing") %>%
  mutate(year = year(Date),
         month= month(Date),
         DOY  = yday(Date)) %>%
  filter(year%in%c(2020,2025), month%in%c(6:8))

temp_density=density(airtemp_dat_summer$Temp,na.rm = TRUE)
temp_density_df=tibble(temp=temp_density$x, density=temp_density$y)%>%
  mutate(density_scaled = density / max(density))

#zackenberg#####
##mosquitoes#####
mos_relative_draws=sweep(mos_func_overall_draws,MARGIN = 1,
  STATS = apply(mos_func_overall_draws, 1, max),FUN = "/")

mos_relative_df=tibble(
  Temperature = mos_temp_pred,
  Median = apply(mos_relative_draws, 2, median),
  Lower = apply(mos_relative_draws, 2, quantile,probs = 0.025),
  Upper = apply(mos_relative_draws, 2, quantile,probs = 0.975))

mos_Topt_med=median(mos_overall_func_Topt)

mos_f2=ggplot()+geom_area(data = temp_density_df,aes(x = temp,y = density_scaled),
    fill = "#829BB7",alpha = 0.45)+
# geom_ribbon(data = mos_relative_df,
#     aes(x = Temperature,ymin = Lower,ymax = Upper),fill = "#39836A",alpha = 0.20)+
  geom_line(data = mos_relative_df,aes(x = Temperature,
      y = Median),colour = "#39836A",
    linewidth = 1.2)+geom_vline(xintercept = mos_Topt_med,
    linetype = "dashed",colour = "#39836A")+
  annotate("text",x = mos_Topt_med,
    y = 1.05,label = paste0("Topt =",round(mos_Topt_med, 2)),colour = "#39836A")+
  scale_y_continuous(breaks = seq(0, 1, 0.25),
    labels = scales::label_percent())+
  labs(x = "Temperature (°C)",y = "Relative locomotor performance")+
  theme_classic(base_size = 14)+ggtitle("mosquitoes")

##muscids#####
mus_relative_draws=sweep(mus_func_overall_draws,MARGIN = 1,
                         STATS = apply(mus_func_overall_draws, 1, max),FUN = "/")

mus_relative_df=tibble(
  Temperature = mus_temp_pred,
  Median = apply(mus_relative_draws, 2, median),
  Lower = apply(mus_relative_draws, 2, quantile,probs = 0.025),
  Upper = apply(mus_relative_draws, 2, quantile,probs = 0.975))

mus_Topt_med=median(mus_overall_func_Topt)

mus_f2=ggplot()+geom_area(data = temp_density_df,aes(x = temp,y = density_scaled),
                          fill = "#829BB7",alpha = 0.45)+
  # geom_ribbon(data = mus_relative_df,
  #     aes(x = Temperature,ymin = Lower,ymax = Upper),fill = "#39836A",alpha = 0.20)+
  geom_line(data = mus_relative_df,aes(x = Temperature,
                                       y = Median),colour = "#39836A",
            linewidth = 1.2)+geom_vline(xintercept = mus_Topt_med,
                                        linetype = "dashed",colour = "#39836A")+
  annotate("text",x = mus_Topt_med,
           y = 1.05,label = paste0("Topt =",round(mus_Topt_med, 2)) ,colour = "#39836A")+
  scale_y_continuous(breaks = seq(0, 1, 0.25),
                     labels = scales::label_percent())+
  labs(x = "Temperature (°C)",y = "Relative locomotor performance")+
  theme_classic(base_size = 14)+ggtitle("muscids")

##empidids#####
emp_relative_draws=sweep(emp_func_overall_draws,MARGIN = 1,
                         STATS = apply(emp_func_overall_draws, 1, max),FUN = "/")

emp_relative_df=tibble(
  Temperature = emp_temp_pred,
  Median = apply(emp_relative_draws, 2, median),
  Lower = apply(emp_relative_draws, 2, quantile,probs = 0.025),
  Upper = apply(emp_relative_draws, 2, quantile,probs = 0.975))

emp_Topt_med=median(emp_overall_func_Topt)

emp_f2=ggplot()+geom_area(data = temp_density_df,aes(x = temp,y = density_scaled),
                          fill = "#829BB7",alpha = 0.45)+
  # geom_ribbon(data = emp_relative_df,
  #     aes(x = Temperature,ymin = Lower,ymax = Upper),fill = "#39836A",alpha = 0.20)+
  geom_line(data = emp_relative_df,aes(x = Temperature,
                                       y = Median),colour = "#39836A",
            linewidth = 1.2)+geom_vline(xintercept = emp_Topt_med,
                                        linetype = "dashed",colour = "#39836A")+
  annotate("text",x = emp_Topt_med,
           y = 1.05,label = paste0("Topt =",round(emp_Topt_med, 2)) ,colour = "#39836A")+
  scale_y_continuous(breaks = seq(0, 1, 0.25),
                     labels = scales::label_percent())+
  labs(x = "Temperature (°C)",y = "Relative locomotor performance")+
  theme_classic(base_size = 14)+ggtitle("empidids")

##wolf spiders####
ws_relative_draws=sweep(ws_func_overall_draws,MARGIN = 1,
                        STATS = apply(ws_func_overall_draws, 1, max),FUN = "/")

ws_relative_df=tibble(
  Temperature = ws_temp_pred,
  Median = apply(ws_relative_draws, 2, median),
  Lower = apply(ws_relative_draws, 2, quantile,probs = 0.025),
  Upper = apply(ws_relative_draws, 2, quantile,probs = 0.975))

ws_Topt_med=median(ws_overall_func_Topt)

ws_f2=ggplot()+geom_area(data = temp_density_df,aes(x = temp,y = density_scaled),
                         fill = "#829BB7",alpha = 0.45)+
  # geom_ribbon(data = ws_relative_df,
  #     aes(x = Temperature,ymin = Lower,ymax = Upper),fill = "#39836A",alpha = 0.20)+
  geom_line(data = ws_relative_df,aes(x = Temperature,
                                      y = Median),colour = "#39836A",
            linewidth = 1.2)+geom_vline(xintercept = ws_Topt_med,
                                        linetype = "dashed",colour = "#39836A")+
  annotate("text",x = ws_Topt_med,
           y = 1.05,label = paste0("Topt =",round(ws_Topt_med, 2)),colour = "#39836A")+
  scale_y_continuous(breaks = seq(0, 1, 0.25),
                     labels = scales::label_percent())+
  labs(x = "Temperature (°C)",y = "Relative locomotor performance")+
  theme_classic(base_size = 14)+ggtitle("wolf spiders")

##craneflies####
cran_relative_draws=sweep(cran_overall_draws,MARGIN = 1,
                          STATS = apply(cran_overall_draws, 1, max),FUN = "/")

cran_relative_df=tibble(
  Temperature = cran_temp_pred,
  Median = apply(cran_relative_draws, 2, median),
  Lower = apply(cran_relative_draws, 2, quantile,probs = 0.025),
  Upper = apply(cran_relative_draws, 2, quantile,probs = 0.975))

cran_Topt_med=median(cran_overall_Topt)

cran_f2=ggplot()+geom_area(data = temp_density_df,aes(x = temp,y = density_scaled),
                           fill = "#829BB7",alpha = 0.45)+
  # geom_ribbon(data = cran_relative_df,
  #     aes(x = Temperature,ymin = Lower,ymax = Upper),fill = "#39836A",alpha = 0.20)+
  geom_line(data = cran_relative_df,aes(x = Temperature,
                                        y = Median),colour = "#39836A",
            linewidth = 1.2)+geom_vline(xintercept = cran_Topt_med,
                                        linetype = "dashed",colour = "#39836A")+
  annotate("text",x = cran_Topt_med,
           y = 1.05,label = paste0("Topt =",round(cran_Topt_med, 2)),colour = "#39836A")+
  scale_y_continuous(breaks = seq(0, 1, 0.25),
                     labels = scales::label_percent())+
  labs(x = "Temperature (°C)",y = "Relative locomotor performance")+
  theme_classic(base_size = 14)+ggtitle("craneflies")

#predicted performance####
get_env_performance=function(relative_draws,temp_pred,env_temp) {
  
  env_temp <- env_temp[is.finite(env_temp)]
  
  stopifnot(length(env_temp) > 0)
  
  # Check whether temperatures are covered by prediction grid
  covered <- env_temp >= min(temp_pred) &
    env_temp <= max(temp_pred)
  
  if (!all(covered)) {
    warning("Some environmental temperatures are outside the prediction grid.")}
  
  env_temp_use <- env_temp[covered]
  
  stopifnot(length(env_temp_use) > 0)
  
  # Calculate expected performance for each posterior draw
  expected <- apply(relative_draws, 1,function(x) {
    pred <- approx(x = temp_pred,y = x,xout = env_temp_use)$y
    mean(pred)})
  
  return(list(draws = expected,
              summary= 
                quantile(expected,probs = c(0.025, 0.5, 0.975)),
              coverage = mean(covered)))}

emp_perf=get_env_performance(relative_draws = emp_relative_draws,
                             temp_pred = emp_temp_pred,env_temp = airtemp_dat_summer$Temp)

mos_perf=get_env_performance(relative_draws = mos_relative_draws,
                             temp_pred = mos_temp_pred,env_temp = airtemp_dat_summer$Temp)
mus_perf=get_env_performance(relative_draws = mus_relative_draws,
                             temp_pred = mus_temp_pred,env_temp = airtemp_dat_summer$Temp)
ws_perf=get_env_performance(relative_draws = ws_relative_draws,
                            temp_pred = ws_temp_pred,env_temp = airtemp_dat_summer$Temp)
cran_perf=get_env_performance(relative_draws = cran_relative_draws,
                              temp_pred = cran_temp_pred,env_temp = airtemp_dat_summer$Temp)

emp_perf$summary
mos_perf$summary
mus_perf$summary
ws_perf$summary
cran_perf$summary
