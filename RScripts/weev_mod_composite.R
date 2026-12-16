weev_CTmax_mean <- 37.8
weev_CTmax_sd   <- 1.75

weev_func_prob=1-pnorm(weev_temp_pred,mean=weev_CTmax_mean,sd=weev_CTmax_sd)
#we assume normal distribution of CTmax values

#data frame
weev_func_curve=data.frame(temp=weev_temp_pred,p_func=weev_func_prob)

ggplot(weev_func_curve,aes(x = temp,y = p_func))+
  geom_line(linewidth = 1.2)+
  geom_vline(xintercept = weev_CTmax_mean,linetype = 2)+
  theme_classic()+scale_y_continuous(
    limits = c(0, 1)) +
  labs(x = "Temperature (°C)",y = "Probability of remaining functional")+
  ggtitle("empidids (ZAC only)")

#ADD P(func) to overall_draws; element-wise (assign a P(func) to each temp)
weev_func_overall_draws=weev_overall_draws *
  matrix(weev_func_prob,nrow = nrow(weev_overall_draws),
         ncol = length(weev_func_prob),byrow = TRUE)

weev_func_overall_curve=summarise_curve(
  weev_func_overall_draws,weev_temp_pred)

weev_func_overall_lines=posterior_lines(
  weev_func_overall_draws,
  weev_temp_pred,n_draws = n_draw_lines)

weev_overall_func_Topt=apply(weev_func_overall_draws,1,function(x) {weev_temp_pred[which.max(x)]})
quantile(weev_overall_func_Topt, probs=c(0.025,0.5, 0.975))

weev_overall_func_Tmin=apply( weev_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
weev_temp_pred[min(inds)]})

weev_overall_func_Tmax=apply( weev_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
weev_temp_pred[max(inds)]})

weev_func_Topt_med=median(weev_overall_func_Topt)
weev_func_Tmin_med=median(weev_overall_func_Tmin)
weev_func_Tmax_med=median(weev_overall_func_Tmax)

#alpha and beta now AKA thermal limits because they aren't really estimated form flexTPC
#ALPHA IS SYMMETRY
#BETA IS BREADTH
weev_overall_func_alpha=(weev_overall_func_Topt - weev_overall_func_Tmin)/(weev_overall_func_Tmax - weev_overall_func_Tmin)
weev_overall_func_beta= weev_overall_func_Tmax-weev_overall_func_Tmin

weev_func_alpha_med=median(weev_overall_func_alpha)
weev_func_beta_med=median(weev_overall_func_beta)

#if we want breadth to be like beta (dimensionless shape from 0-1)
weev_func_relbreadth=(weev_overall_func_Tmax-weev_overall_func_Tmin)/
  (max(weev_temp_pred) - min(weev_temp_pred))

weev_func_relbeta_med=median(weev_func_relbreadth)

#plot new overall performance

weev_p_func=ggplot()+geom_line(data = weev_func_overall_lines,
                             aes(x = temp,y = value,group = draw),alpha = 0.06,
                             linewidth = 0.3)+
  geom_ribbon(data = weev_func_overall_curve,
              aes(x = temp,ymin = lower,ymax = upper),alpha = 0.2) +
  geom_line(data = weev_func_overall_curve,
            aes(x = temp,y = median),linewidth = 1.1)+
  geom_point(data =weev_dat,aes(x = loc_temp,y = if_else(movement == 0, 0, speed)),alpha = 0.4)+
  geom_vline(xintercept = weev_func_Topt_med,linetype = 2)+
  geom_vline(xintercept=weev_func_Tmin_med, lty=2, col="grey", lwd=1)+
  geom_vline(xintercept=weev_func_Tmax_med, lty=2, col="grey", lwd=1)+
  # annotate( "text", x = Inf,y = Inf,label = paste0("asymmetry = ", round(mus_func_alpha_med, 3),   "\n",
  #           "breadth = ", round(mus_func_relbeta_med, 3)),hjust=2.05,vjust =2.2)+
  labs(x = "Temperature (°C)", y = "overall performance")+
  theme_classic()+labs(x = "Temperature (°C)",y="Functional locomotor performance")+
  ggtitle("weevils")

weev_p_func
