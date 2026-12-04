#2026 ONLY
mos_CTmax_mean <- 33.23
mos_CTmax_sd   <- 2.34

mos_func_prob=1-pnorm(mos_temp_pred,mean=mos_CTmax_mean,sd=mos_CTmax_sd)
#we assume normal distribution of CTmax values

#data frame
mos_func_curve=data.frame(temp=mos_temp_pred,p_func=mos_func_prob)

ggplot(mos_func_curve,aes(x = temp,y = p_func))+
  geom_line(linewidth = 1.2)+
  geom_vline(xintercept = mos_CTmax_mean,linetype = 2)+
  theme_classic()+scale_y_continuous(
    limits = c(0, 1)) +
  labs(x = "Temperature (°C)",y = "Probability of remaining functional")+
  ggtitle("mosquitoes (ZAC only)")

#ADD P(func) to overall_draws
mos_func_overall_draws=mos_overall_draws *
  matrix(mos_func_prob,nrow = nrow(mos_overall_draws),
         ncol = length(mos_func_prob),byrow = TRUE)

mos_func_overall_curve=summarise_curve(
  mos_func_overall_draws,mos_temp_pred)

mos_func_overall_lines=posterior_lines(
  mos_func_overall_draws,
  mos_temp_pred,n_draws = n_draw_lines)

mos_overall_func_Topt=apply(mos_func_overall_draws,1,function(x) {mos_temp_pred[which.max(x)]})
quantile(mos_overall_func_Topt, probs=c(0.025,0.5, 0.975))

mos_overall_func_Tmin=apply( mos_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
mos_temp_pred[min(inds)]})

mos_overall_func_Tmax=apply( mos_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
mos_temp_pred[max(inds)]})

mos_func_Topt_med=median(mos_overall_func_Topt)
mos_func_Tmin_med=median(mos_overall_func_Tmin)
mos_func_Tmax_med=median(mos_overall_func_Tmax)

#alpha and beta now AKA thermal limits because they aren't really estimated form flexTPC
#ALPHA IS SYMMETRY
#BETA IS BREADTH
mos_overall_func_alpha=(mos_overall_func_Topt - mos_overall_func_Tmin)/(mos_overall_func_Tmax - mos_overall_func_Tmin)
mos_overall_func_beta= mos_overall_func_Tmax-mos_overall_func_Tmin

mos_func_alpha_med=median(mos_overall_func_alpha)
mos_func_beta_med=median(mos_overall_func_beta)

#if we want breadth to be like beta (dimensionless shape from 0-1)
mos_func_relbreadth=(mos_overall_func_Tmax-mos_overall_func_Tmin)/
  (max(mos_temp_pred) - min(mos_temp_pred))

mos_func_relbeta_med=median(mos_func_relbreadth)

#plot new overall performance

mos_p_func=ggplot()+geom_line(data = mos_func_overall_lines,
                              aes(x = temp,y = value,group = draw),alpha = 0.06,
                              linewidth = 0.3)+
  geom_ribbon(data = mos_func_overall_curve,
              aes(x = temp,ymin = lower,ymax = upper),alpha = 0.2) +
  geom_line(data = mos_func_overall_curve,
            aes(x = temp,y = median),linewidth = 1.1)+
  geom_point(data =mos_dat,aes(x = loc_temp,y = if_else(movement == 0, 0, speed)),alpha = 0.4)+
  geom_vline(xintercept = mos_func_Topt_med,linetype = 2)+
  geom_vline(xintercept=mos_func_Tmin_med, lty=2, col="grey", lwd=1)+
  geom_vline(xintercept=mos_func_Tmax_med, lty=2, col="grey", lwd=1)+
  annotate( "text", x = Inf,y = Inf,
            label = paste0("asymmetry = ", round(mos_func_alpha_med, 3),   "\n",
                           "breadth = ", round(mos_func_relbeta_med, 3)),
            hjust=2.05,vjust =2.2)+labs(x = "Temperature (°C)",
                                        y = "overall performance")+
  theme_classic()+labs(x = "Temperature (°C)",y="Functional locomotor performance")+
  ggtitle("mosquitoes (ZAC only)")

mos_p_func
