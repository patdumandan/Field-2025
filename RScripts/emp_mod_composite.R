emp_CTmax_mean <- 32.55
emp_CTmax_sd   <- 1.60

emp_func_prob=1-pnorm(emp_temp_pred,mean=emp_CTmax_mean,sd=emp_CTmax_sd)
#we assume normal distribution of CTmax values

#data frame
emp_func_curve=data.frame(temp=emp_temp_pred,p_func=emp_func_prob)

ggplot(emp_func_curve,aes(x = temp,y = p_func))+
  geom_line(linewidth = 1.2)+
  geom_vline(xintercept = emp_CTmax_mean,linetype = 2)+
  theme_classic()+scale_y_continuous(
    limits = c(0, 1)) +
  labs(x = "Temperature (°C)",y = "Probability of remaining functional")+
  ggtitle("empidids (ZAC only)")

#ADD P(func) to overall_draws; element-wise (assign a P(func) to each temp)
emp_func_overall_draws=emp_overall_draws *
  matrix(emp_func_prob,nrow = nrow(emp_overall_draws),
         ncol = length(emp_func_prob),byrow = TRUE)

emp_func_overall_curve=summarise_curve(
  emp_func_overall_draws,emp_temp_pred)

emp_func_overall_lines=posterior_lines(
  emp_func_overall_draws,
  emp_temp_pred,n_draws = n_draw_lines)

emp_overall_func_Topt=apply(emp_func_overall_draws,1,function(x) {emp_temp_pred[which.max(x)]})
quantile(emp_overall_func_Topt, probs=c(0.025,0.5, 0.975))

emp_overall_func_Tmin=apply( emp_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
emp_temp_pred[min(inds)]})

emp_overall_func_Tmax=apply( emp_func_overall_draws,1,function(x) 
{cutoff=0.05 * max(x) #set at 5% of maximum temp
inds <- which(x >= cutoff)
# if(length(inds) == 0) {
#       return(NA_real_)}
emp_temp_pred[max(inds)]})

emp_func_Topt_med=median(emp_overall_func_Topt)
emp_func_Tmin_med=median(emp_overall_func_Tmin)
emp_func_Tmax_med=median(emp_overall_func_Tmax)

#alpha and beta now AKA thermal limits because they aren't really estimated form flexTPC
#ALPHA IS SYMMETRY
#BETA IS BREADTH
emp_overall_func_alpha=(emp_overall_func_Topt - emp_overall_func_Tmin)/(emp_overall_func_Tmax - emp_overall_func_Tmin)
emp_overall_func_beta= emp_overall_func_Tmax-emp_overall_func_Tmin

emp_func_alpha_med=median(emp_overall_func_alpha)
emp_func_beta_med=median(emp_overall_func_beta)

#if we want breadth to be like beta (dimensionless shape from 0-1)
emp_func_relbreadth=(emp_overall_func_Tmax-emp_overall_func_Tmin)/
  (max(emp_temp_pred) - min(emp_temp_pred))

emp_func_relbeta_med=median(emp_func_relbreadth)

#plot new overall performance

emp_p_func=ggplot()+geom_line(data = emp_func_overall_lines,
                             aes(x = temp,y = value,group = draw),alpha = 0.06,
                             linewidth = 0.3)+
  geom_ribbon(data = emp_func_overall_curve,
              aes(x = temp,ymin = lower,ymax = upper),alpha = 0.2) +
  geom_line(data = emp_func_overall_curve,
            aes(x = temp,y = median),linewidth = 1.1)+
  geom_point(data =emp_dat,aes(x = loc_temp,y = if_else(movement == 0, 0, speed)),alpha = 0.4)+
  geom_vline(xintercept = emp_func_Topt_med,linetype = 2)+
  geom_vline(xintercept=emp_func_Tmin_med, lty=2, col="grey", lwd=1)+
  geom_vline(xintercept=emp_func_Tmax_med, lty=2, col="grey", lwd=1)+
  annotate( "text", x = Inf,y = Inf,
            label = paste0("asymmetry = ", round(emp_func_alpha_med, 3),   "\n",
                           "breadth = ", round(emp_func_relbeta_med, 3)),
            hjust=2.05,vjust =2.2)+labs(x = "Temperature (°C)",
                                        y = "overall performance")+
  theme_classic()+labs(x = "Temperature (°C)",y="Functional locomotor performance")+
  ggtitle("empidids (ZAC only)")

emp_p_func
