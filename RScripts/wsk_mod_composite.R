#calculate P(functional|T) WHERE
# P(functional|T)= P(CTmax>T)

#because we now want to do:L(T)=P(move)xE(speed|move,T)xP(func)
wsk_CTmax_mean=42
wsk_CTmax_sd=1.14

#wsk_CTmax_mean=35.52
#wsk_CTmax_sd=2.94

#proportion of indivs whose CTmax is above the temp
wsk_func_prob=1-pnorm(wsk_temp_pred,mean=wsk_CTmax_mean,sd=wsk_CTmax_sd)
#we assume normal distribution of CTmax values

#data frame
wsk_func_curve=data.frame(temp=wsk_temp_pred,p_func=wsk_func_prob)

ggplot(wsk_func_curve,aes(x = temp,y = p_func))+
  geom_line(linewidth = 1.2)+
  geom_vline(xintercept = wsk_CTmax_mean,linetype = 2)+
  theme_classic()+scale_y_continuous(
    limits = c(0, 1)) +
  labs(x = "Temperature (°C)",y = "Probability of remaining functional")+
  ggtitle("wolf spiders (ZAC only)")

#ADD P(func) to overall_draws
wsk_func_overall_draws=wsk_overall_draws *
  matrix(wsk_func_prob,nrow = nrow(wsk_overall_draws),
         ncol = length(wsk_func_prob),byrow = TRUE)

wsk_func_overall_curve=summarise_curve(
  wsk_func_overall_draws,wsk_temp_pred)

wsk_func_overall_lines=posterior_lines(
  wsk_func_overall_draws,
  wsk_temp_pred,n_draws = n_draw_lines)

wsk_overall_func_Topt=apply(wsk_func_overall_draws,1,function(x) {wsk_temp_pred[which.max(x)]})
quantile(wsk_overall_func_Topt, probs=c(0.025,0.5, 0.975))

wsk_overall_func_Tmin=apply( wsk_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
wsk_temp_pred[min(inds)]})

wsk_overall_func_Tmax=apply( wsk_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
wsk_temp_pred[max(inds)]})

wsk_func_Topt_med=median(wsk_overall_func_Topt)
wsk_func_Tmin_med=median(wsk_overall_func_Tmin)
wsk_func_Tmax_med=median(wsk_overall_func_Tmax)

#alpha and beta now AKA thermal limits because they aren't really estimated form flexTPC
#ALPHA IS SYMMETRY
#BETA IS BREADTH
wsk_overall_func_alpha=(wsk_overall_func_Topt - wsk_overall_func_Tmin)/(wsk_overall_func_Tmax - wsk_overall_func_Tmin)
wsk_overall_func_beta= wsk_overall_func_Tmax-wsk_overall_func_Tmin

wsk_func_alpha_med=median(wsk_overall_func_alpha)
wsk_func_beta_med=median(wsk_overall_func_beta)

#if we want breadth to be like beta (dimensionless shape from 0-1)
wsk_func_relbreadth=(wsk_overall_func_Tmax-wsk_overall_func_Tmin)/
  (max(wsk_temp_pred) - min(wsk_temp_pred))

wsk_func_relbeta_med=median(wsk_func_relbreadth)

#plot new overall performance

wsk_p_func=ggplot()+geom_line(data = wsk_func_overall_lines,
                              aes(x = temp,y = value,group = draw),alpha = 0.06,
                              linewidth = 0.3)+
  geom_ribbon(data = wsk_func_overall_curve,
              aes(x = temp,ymin = lower,ymax = upper),alpha = 0.2) +
  geom_line(data = wsk_func_overall_curve,
            aes(x = temp,y = median),linewidth = 1.1)+
  geom_point(data =ws_dat_kobb,aes(x = loc_temp,y = if_else(movement == 0, 0, speed)),alpha = 0.4)+
  geom_vline(xintercept = wsk_func_Topt_med,linetype = 2)+
  geom_vline(xintercept=wsk_func_Tmin_med, lty=2, col="grey", lwd=1)+
  geom_vline(xintercept=wsk_func_Tmax_med, lty=2, col="grey", lwd=1)+
  # annotate( "text", x = Inf,y = Inf,label = paste0("asymmetry = ", round(wsk_func_alpha_med, 3),   "\n",
  #           "breadth = ", round(wsk_func_relbeta_med, 3)),hjust=2.05,vjust =2.2)+
  labs(x = "Temperature (°C)", y = "overall performance")+
  theme_classic()+labs(x = "Temperature (°C)",y="Functional locomotor performance")+
  ggtitle("wolf spiders")

wsk_p_func

