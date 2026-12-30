# production_farm.R
# Cell-level physical production and unit costs using Cobb-Douglas:
#   Y_it = theta_it * L_it^alpha * K_avail_it^(1-alpha)
#
# Timing:
#   - current production uses only installed productive capital inherited from the past: K_avail
#   - current investment orders I_order are paid in t but only become productive in t+1

production_farm_f <- function(){
    
    for(i in 1:x){
        for(k in 1:y){
            
            if(world[i,k,t,p] == 0 || world[i,k,t,p] == 9999){
                pot_output[i,k,t,p] <<- 0
                output[i,k,t,p]     <<- 0
                cost[i,k,t,p]       <<- Inf
            }else{
                
                th <- theta[i,k,t,p]
                if(is.na(th) || th <= 0) th <- 1e-8
                
                Li <- L[i,k,t,p]
                Ki <- K_avail[i,k,t,p]
                Ii <- I_order[i,k,t,p]
                
                if(is.na(Li) || !is.finite(Li) || Li < 0) Li <- 0
                if(is.na(Ki) || !is.finite(Ki) || Ki < 0) Ki <- 0
                if(is.na(Ii) || !is.finite(Ii) || Ii < 0) Ii <- 0
                
                pot <- 0
                if(Li > 0 && Ki > 0){
                    pot <- th * (Li ^ alpha) * (Ki ^ (1 - alpha))
                }else{
                    pot <- 0
                }
                
                pot_output[i,k,t,p] <<- pot
                
                # Output loss convention (as in the original rd_f): use output_lost at t-1
                loss_prev <- output_lost[i,k,t-1,p]
                if(is.na(loss_prev) || loss_prev < 0) loss_prev <- 0
                if(loss_prev >= 1) loss_prev <- 0.99
                
                output[i,k,t,p] <<- pot * (1 - loss_prev)
                
                # Current unit cost:
                # - labor cost paid in t
                # - investment order paid in t
                # - inherited productive capital is not repurchased in t
                if(!is.na(pot) && is.finite(pot) && pot > 0){
                    cost[i,k,t,p] <<- (wage[t,p] * Li + rK[t,p] * Ii) / pot + price_land[i,k,t,p]
                }else{
                    cost[i,k,t,p] <<- Inf
                }
            }
        }
    }
}