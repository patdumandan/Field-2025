#calculate P(functional|T) WHERE
# P(functional|T)= P(CTmax>T)

#because we now want to do:L(T)=P(move)xE(speed|move,T)xP(func)
ws_CTmax_mean=42.55
ws_CTmax_sd=4.09

#proportion of indivs whose CTmax is above the temp
ws_func_prob=1-pnorm(ws_temp_pred,mean=ws_CTmax_mean,sd=ws_CTmax_sd)
#we assume normal distribution of CTmax values

#data frame
ws_func_curve=data.frame(temp=ws_temp_pred,p_func=ws_func_prob)

ggplot(ws_func_curve,aes(x = temp,y = p_func))+
  geom_line(linewidth = 1.2)+
  geom_vline(xintercept = ws_CTmax_mean,linetype = 2)+
  theme_classic()+scale_y_continuous(
    limits = c(0, 1)) +
  labs(x = "Temperature (°C)",y = "Probability of remaining functional")+
  ggtitle("wolf spiders (ZAC only)")

#ADD P(func) to overall_draws
ws_func_overall_draws=ws_overall_draws *
  matrix(ws_func_prob,nrow = nrow(ws_overall_draws),
         ncol = length(ws_func_prob),byrow = TRUE)

ws_func_overall_curve=summarise_curve(
    ws_func_overall_draws,ws_temp_pred)

ws_func_overall_lines=posterior_lines(
    ws_func_overall_draws,
    ws_temp_pred,n_draws = n_draw_lines)

ws_overall_func_Topt=apply(ws_func_overall_draws,1,function(x) {ws_temp_pred[which.max(x)]})
quantile(ws_overall_func_Topt, probs=c(0.025,0.5, 0.975))

ws_overall_func_Tmin=apply( ws_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
ws_temp_pred[min(inds)]})

ws_overall_func_Tmax=apply( ws_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
ws_temp_pred[max(inds)]})

ws_func_Topt_med=median(ws_overall_func_Topt)
ws_func_Tmin_med=median(ws_overall_func_Tmin)
ws_func_Tmax_med=median(ws_overall_func_Tmax)

#alpha and beta now AKA thermal limits because they aren't really estimated form flexTPC
#ALPHA IS SYMMETRY
#BETA IS BREADTH
ws_overall_func_alpha=(ws_overall_func_Topt - ws_overall_func_Tmin)/(ws_overall_func_Tmax - ws_overall_func_Tmin)
ws_overall_func_beta= ws_overall_func_Tmax-ws_overall_func_Tmin

ws_func_alpha_med=median(ws_overall_func_alpha)
ws_func_beta_med=median(ws_overall_func_beta)

#if we want breadth to be like beta (dimensionless shape from 0-1)
ws_func_relbreadth=(ws_overall_func_Tmax-ws_overall_func_Tmin)/
  (max(ws_temp_pred) - min(ws_temp_pred))

ws_func_relbeta_med=median(ws_func_relbreadth)

#plot new overall performance

ws_p_func=ggplot()+geom_line(data = ws_func_overall_lines,
    aes(x = temp,y = value,group = draw),alpha = 0.06,
    linewidth = 0.3)+
  geom_ribbon(data = ws_func_overall_curve,
    aes(x = temp,ymin = lower,ymax = upper),alpha = 0.2) +
  geom_line(data = ws_func_overall_curve,
               aes(x = temp,y = median),linewidth = 1.1)+
  geom_point(data =ws_dat,aes(x = loc_temp,y = if_else(movement == 0, 0, speed)),alpha = 0.4)+
  geom_vline(xintercept = ws_func_Topt_med,linetype = 2)+
  geom_vline(xintercept=ws_func_Tmin_med, lty=2, col="grey", lwd=1)+
  geom_vline(xintercept=ws_func_Tmax_med, lty=2, col="grey", lwd=1)+
  annotate( "text", x = Inf,y = Inf,
            label = paste0("asymmetry = ", round(ws_func_alpha_med, 3),   "\n",
                           "breadth = ", round(ws_func_relbeta_med, 3)),
            hjust=2.05,vjust =2.2)+labs(x = "Temperature (°C)",
                                          y = "overall performance")+
  theme_classic()+labs(x = "Temperature (°C)",y="Functional locomotor performance")+
  ggtitle("wolf spiders")

ws_p_func

