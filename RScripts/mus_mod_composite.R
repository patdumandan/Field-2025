#calculate P(functional|T) WHERE
# P(functional|T)= P(CTmax>T)

#because we now want to do:L(T)=P(move)xE(speed|move,T)xP(func)
#these include syrphid thAT hENRIEK id-D
mus_CTmax_mean=35.97
mus_CTmax_sd=2.84

#mus_CTmax_mean=35.52
#mus_CTmax_sd=2.94

#proportion of indivs whose CTmax is above the temp
mus_func_prob=1-pnorm(mus_temp_pred,mean=mus_CTmax_mean,sd=mus_CTmax_sd)
#we assume normal distribution of CTmax values

#data frame
mus_func_curve=data.frame(temp=mus_temp_pred,p_func=mus_func_prob)

ggplot(mus_func_curve,aes(x = temp,y = p_func))+
  geom_line(linewidth = 1.2)+
  geom_vline(xintercept = mus_CTmax_mean,linetype = 2)+
  theme_classic()+scale_y_continuous(
    limits = c(0, 1)) +
  labs(x = "Temperature (°C)",y = "Probability of remaining functional")+
  ggtitle("wolf spiders (ZAC only)")

#ADD P(func) to overall_draws
mus_func_overall_draws=mus_overall_draws *
  matrix(mus_func_prob,nrow = nrow(mus_overall_draws),
         ncol = length(mus_func_prob),byrow = TRUE)

mus_func_overall_curve=summarise_curve(
  mus_func_overall_draws,mus_temp_pred)

mus_func_overall_lines=posterior_lines(
  mus_func_overall_draws,
  mus_temp_pred,n_draws = n_draw_lines)

mus_overall_func_Topt=apply(mus_func_overall_draws,1,function(x) {mus_temp_pred[which.max(x)]})
quantile(mus_overall_func_Topt, probs=c(0.025,0.5, 0.975))

mus_overall_func_Tmin=apply( mus_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
mus_temp_pred[min(inds)]})

mus_overall_func_Tmax=apply( mus_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
mus_temp_pred[max(inds)]})

mus_func_Topt_med=median(mus_overall_func_Topt)
mus_func_Tmin_med=median(mus_overall_func_Tmin)
mus_func_Tmax_med=median(mus_overall_func_Tmax)

#alpha and beta now AKA thermal limits because they aren't really estimated form flexTPC
#ALPHA IS SYMMETRY
#BETA IS BREADTH
mus_overall_func_alpha=(mus_overall_func_Topt - mus_overall_func_Tmin)/(mus_overall_func_Tmax - mus_overall_func_Tmin)
mus_overall_func_beta= mus_overall_func_Tmax-mus_overall_func_Tmin

mus_func_alpha_med=median(mus_overall_func_alpha)
mus_func_beta_med=median(mus_overall_func_beta)

#if we want breadth to be like beta (dimensionless shape from 0-1)
mus_func_relbreadth=(mus_overall_func_Tmax-mus_overall_func_Tmin)/
  (max(mus_temp_pred) - min(mus_temp_pred))

mus_func_relbeta_med=median(mus_func_relbreadth)

#plot new overall performance

mus_p_func=ggplot()+geom_line(data = mus_func_overall_lines,
                             aes(x = temp,y = value,group = draw),alpha = 0.06,
                             linewidth = 0.3)+
  geom_ribbon(data = mus_func_overall_curve,
              aes(x = temp,ymin = lower,ymax = upper),alpha = 0.2) +
  geom_line(data = mus_func_overall_curve,
            aes(x = temp,y = median),linewidth = 1.1)+
  geom_point(data =mus_dat,aes(x = loc_temp,y = if_else(movement == 0, 0, speed)),alpha = 0.4)+
  geom_vline(xintercept = mus_func_Topt_med,linetype = 2)+
  geom_vline(xintercept=mus_func_Tmin_med, lty=2, col="grey", lwd=1)+
  geom_vline(xintercept=mus_func_Tmax_med, lty=2, col="grey", lwd=1)+
  annotate( "text", x = Inf,y = Inf,
            label = paste0("asymmetry = ", round(mus_func_alpha_med, 3),   "\n",
                           "breadth = ", round(mus_func_relbeta_med, 3)),
            hjust=2.05,vjust =2.2)+labs(x = "Temperature (°C)",
                                        y = "overall performance")+
  theme_classic()+labs(x = "Temperature (°C)",y="Functional locomotor performance")+
  ggtitle("muscids (ZAC only)")

mus_p_func

