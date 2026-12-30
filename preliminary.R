#### PRELIMINARIES
#Contains preliminary code chunks to be reproduced at the beginning of each time step

preliminary_f <- function(){
    
    if(flag_suspend_ergodic==1){
        if(t<ergodic_trans){
            flag_auction          <<- 0
            flag_deforestation    <<- 0
            flag_land_abandon     <<- 0 
        }else{
            if(t==ergodic_trans){
                flag_auction          <<- 1
                flag_deforestation    <<- 1
                flag_land_abandon     <<- 1 
            }
        }
    }
    
    world[,,t,p] <<- world[,,t-1,p]
    agri[,,t,p] <<- agri[,,t-1,p]
    
    grabbed_land[,,t,p] <<- grabbed_land[,,t-1,p]
    grab_age[,,t,p]     <<- grab_age[,,t-1,p]
    lg_embargo[,,t,p]   <<- lg_embargo[,,t-1,p]
    lg_embargo_age[,,t,p] <<- lg_embargo_age[,,t-1,p]
    
    if(flag_land_grabbing==1){
        sold_pos <- which(cells_on_sale_LG[, "active", p] == 1)
        if(length(sold_pos)>0){
            cells_on_sale_LG[sold_pos, "sold_this_period", p] <<- 0
        }
    }
    
    if(flag_land_grabbing==1){
        emb_cells <- which(lg_embargo[,,t,p] == 1, arr.ind = TRUE)
        if(nrow(emb_cells) > 0){
            for(ei in 1:nrow(emb_cells)){
                ii <- emb_cells[ei, "row"]
                kk <- emb_cells[ei, "col"]
                lg_embargo_age[ii,kk,t,p] <<- lg_embargo_age[ii,kk,t,p] + 1
                world[ii,kk,t,p] <<- 9999
                agri[ii,kk,t,p]  <<- 0
                if(lg_embargo_age[ii,kk,t,p] >= T_embargo_LG){
                    lg_embargo[ii,kk,t,p]     <<- 0
                    lg_embargo_age[ii,kk,t,p] <<- 0
                    world[ii,kk,t,p]          <<- 0
                    agri[ii,kk,t,p]           <<- 0
                }
            }
        }
    }
    
    if(t>time_to_forest){
        wasteland_coord <<- which(world[,,t,p]==9999, arr.ind = T)
        if(nrow(wasteland_coord)!=0){
            for(o in 1:nrow(wasteland_coord)){
                if(lg_embargo[wasteland_coord[o,"row"],wasteland_coord[o,"col"],t,p] == 0 && !any(world[wasteland_coord[o,"row"],wasteland_coord[o,"col"],t:(t-time_to_forest),p]!=9999)){
                    world[wasteland_coord[o,"row"],wasteland_coord[o,"col"],t,p] <<- 0
                    loss[wasteland_coord[o,"row"],wasteland_coord[o,"col"],t,p] <<- 0
                    if(exists("last_deforest")){
                        last_deforest[wasteland_coord[o,"row"],wasteland_coord[o,"col"],p] <<- NA_integer_
                    }
                } 
            }
        }
    }
    
    if(t==2){
        prod_growth <<- 0.1
    }else{
        prod_growth <<- log(mean(theta[,,t-1,p])) - log(mean(theta[,,t-2,p]))
    }
    
    if(t==2){
        wage_shock  <<- 0
    }else{
        wage_shock  <<- log(sum(L[,,t-1,p])) - log(sum(L[,,t-2,p]))
    }
    
    demand_noise[t,p] <<- rnorm(1,0,0.01)
    demand[t,p]       <<- (demand[t-1,p] + demand_rate)*(1 + demand_noise[t,p])
    
    if(flag_climate==2){
        demand[t,p] <<- as.numeric(baseline_climate_demand[baseline_climate_demand$time==t & baseline_climate_demand$mc==p,"demand"] )
    }
    
    z <<- 1
    for (z in 1:dim(existing_producers)[1]){
        property <<- which(world[,,t,p]==z, arr.ind = T)
        if(nrow(property)==0){
            existing_producers[z,t,p]   <<- 0
            n_property[z,t,p]           <<- 0 
        }else{
            existing_producers[z,t,p]   <<- 1
            n_property[z,t,p]           <<- nrow(property)
        }
    }
    
    forests[t,p] <<- sum(world[,,t,p]==0)
    if(forests[t,p]==(x*y)){
        print(paste("WARNING: World is covered with forests at time ",t, ": Welcome to the jungle.", sep = ""))
    }
    
    wastelands[t,p] <<- sum(world[,,t,p]==0)
    if(wastelands[t,p]==(x*y)){
        print(paste("WARNING: World is covered with wastelands at time ",t, sep = ""))
    }
    non_forest_pos <- which(world[,,t,1]!=0, arr.ind = T) 
    
    if(flag_def_policy!=0){
        agri_share_def[t,p] <<- sum(agri[,,t,p]==2)/sum(agri[,,t,p]!=0)
        if(t>ergodic_trans){
            if( (agri_share_def[t-1,p]<tresh_def_pol & agri_share_def[t,p]>tresh_def_pol) | (agri_share_def[t-1,p]>tresh_def_pol & agri_share_def[t,p]<tresh_def_pol) ){
                flag_deforestation <<- 0
            }
        }
    }
}