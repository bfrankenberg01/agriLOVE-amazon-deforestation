gen_logis <- function(t,a,k,b,m,v){
    value <- a + (k-a)/( (1 + exp(-b*(t-m)))^(1/v) )
    return(value)
}

# a: the lower asymptote;
# k: the upper asymptote
# b: the growth rate;
# ν: >0 , affects near which asymptote maximum growth occurs.
# m: starting time. Doesn't change the shape, just shifts the logistic on the right/left. If you want the logistic to be simmetric (entire S) on positive domain, set it equal to time/2


get_close_cells <- function(mx,i,k,ray){
    near.ind <- cbind(rep(i + -ray:ray,length(-ray:ray)),
                      rep(k + -ray:ray,each=length(-ray:ray)))
    near.ind.val <- near.ind[
        !(
            near.ind[, 1] < 1 | near.ind[, 1] > nrow(mx)  |
                near.ind[, 2] < 1 | near.ind[, 2] > ncol(mx)  |
                (near.ind[, 1] == i & near.ind[, 2] == k)
        ),
    ]
    colnames(near.ind.val)    <- c("row", "col") 
    return(near.ind.val)
}

ray_separation <- function(x1,y1,x2,y2){
    
    if(is.na(x1) || is.na(y1) || is.na(x2) || is.na(y2)){
        return(Inf)
    }
    
    x1 <- as.integer(x1)
    y1 <- as.integer(y1)
    x2 <- as.integer(x2)
    y2 <- as.integer(y2)
    
    if(x1 < 1 || x1 > x || y1 < 1 || y1 > y ||
       x2 < 1 || x2 > x || y2 < 1 || y2 > y){
        return(Inf)
    }
    if(x1 == x2 && y1 == y2){
        return(0)
    }
    max_ray <- max(x, y)
    o <- 1
    repeat{
        neighb <- get_close_cells(world[,,t,p], x1, y1, o)
        
        if(nrow(neighb) == 0){
            return(Inf)
        }
        if(any(neighb[,"row"] == x2 & neighb[,"col"] == y2)){
            return(o)
        }
        if(o >= max_ray){
            return(Inf)
        }
        o <- o + 1
    }
}

ray_closest_cell <- function(property,x2,y2){
    if(is.null(nrow(property)) || nrow(property) == 0){
        return(c(row = NA, col = NA))
    }
    
    distances <- array(Inf, dim = nrow(property))
    for (o in 1:nrow(property)) {
        distances[o] <- ray_separation(property[o,"row"],property[o,"col"],x2,y2)
    }
    
    minimum <- min(distances, na.rm = TRUE)
    if(!is.finite(minimum)){
        return(property[1,])
    }
    
    index <- sample(which(distances == minimum),1)
    return(property[index,])
}

get_ray_exact_cells <- function(mx,i,k,ray){
    near.ind <- cbind(rep(i + -ray:ray,length(-ray:ray)),
                      rep(k + -ray:ray,each=length(-ray:ray)))
    near.ind.old<- get_close_cells(mx,i,k,ray-1)
    log_sub <- cbind(near.ind[,1] %in% near.ind.old[,1],near.ind[,2] %in% near.ind.old[,2])
    near.ind <- near.ind[!(log_sub[,1]&log_sub[,2]),]
    near.ind.val <- near.ind[
        !(
            near.ind[, 1] < 1 | near.ind[, 1] > nrow(mx)  |
                near.ind[, 2] < 1 | near.ind[, 2] > ncol(mx)  |
                (near.ind[, 1] == i & near.ind[, 2] == k)
        ),
    ]
    colnames(near.ind.val)    <- c("row", "col") 
    return(near.ind.val)
}

divisors <- function(x){
    y <- seq_len(x)
    y[ x%%y == 0 ]
}

# --- Land grabbing helpers ---
has_adjacent_farm <- function(i,k){
    r1 <- max(1, i-1); r2 <- min(x, i+1)
    c1 <- max(1, k-1); c2 <- min(y, k+1)
    neigh_vals <- as.vector(world[r1:r2, c1:c2, t, p])
    center_idx <- ((i-r1) * (c2-c1+1)) + (k-c1+1)
    if(length(neigh_vals) >= center_idx) neigh_vals <- neigh_vals[-center_idx]
    any(neigh_vals != 0 & neigh_vals != 9999)
}

expected_land_price_LG <- function(i,k){
    
    if(auction_paid_n[p] <= 0){
        return(min_land_price)
    }
    hist_now <- auction_paid_price[1:auction_paid_n[p], , p, drop = FALSE]
    # garantir matriz 2D
    hist_now <- matrix(hist_now, ncol = 4, dimnames = list(NULL, c("row","col","time","price_paid")))
    # remover linhas sem preço
    valid_rows <- which(!is.na(hist_now[, "price_paid"]))
    if(length(valid_rows) == 0){
        return(min_land_price)
    }
    hist_now <- hist_now[valid_rows, , drop = FALSE]
    # filtro temporal
    valid_time <- which(hist_now[, "time"] >= max(1, t - h_landgrabbing) & hist_now[, "time"] < t)
    if(length(valid_time) == 0){
        return(min_land_price)
    }
    hist_now <- hist_now[valid_time, , drop = FALSE]
    # filtro espacial
    local_idx <- c()
    for(rr in 1:nrow(hist_now)){
        d_now <- ray_separation(i, k,
                                as.numeric(hist_now[rr, "row"]),
                                as.numeric(hist_now[rr, "col"]))
        if(d_now <= ray_landgrab){
            local_idx <- c(local_idx, rr)
        }
    }
    if(length(local_idx) > 0){
        val <- mean(as.numeric(hist_now[local_idx, "price_paid"]), na.rm = TRUE)
        if(is.finite(val) && !is.na(val)){
            return(val)
        }
    }
    return(min_land_price)
}

add_cell_on_sale_LG <- function(i,k){
    existing <- which(cells_on_sale_LG[, "active", p] == 1 & cells_on_sale_LG[, "row", p] == i & cells_on_sale_LG[, "col", p] == k)
    if(length(existing) > 0) return(invisible(NULL))
    free_slot <- which(cells_on_sale_LG[, "active", p] == 0)[1]
    if(is.na(free_slot)) stop("No free slot available in cells_on_sale_LG.")
    cells_on_sale_LG[free_slot, "row", p]              <<- i
    cells_on_sale_LG[free_slot, "col", p]              <<- k
    cells_on_sale_LG[free_slot, "active", p]           <<- 1
    cells_on_sale_LG[free_slot, "sold_this_period", p] <<- 0
}