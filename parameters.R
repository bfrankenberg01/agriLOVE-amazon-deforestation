#PARAMETERS 

# Labor
alpha               <- 0.35 #era 0.7                  # labor share in production
labor_eps           <- 0.05                 # labor sensitivity to unfilled demand (to remove)
ud_sens             <- 0.3                  # labor sensitivity to unfilled demand
wealth_buffer       <- 0.7                  # maximum share of liquid assets invested to hire inputs
max_labor           <- 0.5 

# Market Behavior
eps_price           <- 0.007 #era 0.005                 # price sensitivity to excess demand
eps_share           <- 0.5                  # replicator dynamics sensitivity
omega_cost          <- 0.05                 # weight of unit cost in fitness
omega_unfilled      <- 1-omega_cost         # weight of unfilled demand in fitness

# Capital 
eps_K              <- 0.3     # sensitivity of firm-level capital to unfilled demand (legacy, not used)
K_max              <- 0.5     # per-cell cap on installed capital stock
rk_init            <- 10      # kept for backward compatibility; rK now comes from the capital-good sector
eta_input          <- 0.7     # elasticity of desired K/L ratio to relative prices
expected_demand_H  <- 5       # window (H) for expected demand growth calculation (unused)
delta_K            <- 0.03 #era 0.05     # partial depreciation rate of installed capital
mu_cap             <- 0.50    # fixed markup of the capital-good monopolist
B_cap_init         <- 1       # initial productivity of the capital-good monopolist
phi_RD_K           <- 0.05   # share of monopoly profits devoted to R&D
zeta_RD_K          <- 0.1       # tunes innovation-success probability in the capital-good sector (IOTA de AGRI)
gamma_K            <- 1       # Tunes investment - to remove in future (or endogenize)
B_gain_min         <- -0.15   # lower bound of beta distribution
B_gain_max         <-  0.15 #era 0.2  # upper bound of beta distribution
B_alpha            <- 2
B_beta             <- 2

# Miscellaneous
demand_rate         <- 4                    # rate of growth of demand #3 
wage_growth         <- 0.4                  # wage growth
price_forest        <- 0                    # prices of forests
price_conv          <- 2                    # initial price of convetionally farmed lands #10
price_sust          <- 15                   # initial price of sustainably farmed lands #10
sharable_cost_frac  <- 0                    # share of fixed costs sharable with cells owned by the same farmer
price_land_growth   <- 0.1                  # price of land growth #0.38 
price_land_var      <- 0.05                 # multiplicative iid shock on price of land, no-memory
new_farm_bye_periods<- 10
ergodic_trans       <- 100                  # transient for non ergodic processes (switching and soil degradation)

# Cells on sale
rho                 <- 0.3                  # bid sensitivity to geographical closeness
psi                 <- 50                   # bid sensitivity to unfilled demand
min_land_price      <- 0.3                  # minimum offer in auction # calibrar aqui
wealth_share_bid    <- 0.1                  # share of liquid assets used for bids
ud_mean_time        <- 5

# Land grabbing
P_target_LG         <- 0.05                 # probability that an eligible forest cell is targeted by a land grabber
P_enf_LG            <- 0.1                  # per-period probability that a grabbed cell is detected
T_grilagem          <- 3                    # number of periods needed to consolidate possession
C_grilagem          <- 0.5                  # exogenous grabbing cost
ray_landgrab        <- 2                    # radius used to compute expected local land price
h_landgrabbing      <- 10                   # backward window of paid prices used in expectation formation
T_embargo_LG        <- 50                   # embargo duration after failed grabbing

# Market moratorium after deforestation (only active if flag_moratorium==1)
moratorium_penalty      <- 0.50              # fraction of sales lost while punished (0.50 = sells 50% less)
moratorium_length       <- 15                # number of periods the punishment lasts after a deforestation event
moratorium_gain_horizon <- 1                 # gain horizon (periods): value of the NEW cell (proxy: mean profit per cell)
moratorium_loss_horizon <- 1               # loss horizon (periods): value of the MARKET penalty (proxy: firm profit loss from sales cut). Usar sempre em função de 1. ex. se o gain horizon é 10, o loss horizon é 5. Usar o gain horizon 1 e o loss 0.5. (mais facil que modelar do zero)

# Switching Behavior
ray                 <- 2                    # ray of observation
switch_time         <- 30                   # periods after which one can switch
wind_switch         <- 30                   # number of periods observed when evaluating neighbors performance (max = switch time)
tau                 <- 1                    # tunes propensity to switch
tau_delta           <- 0                    # gains and loss with respect to tau for conventional and sustainables (see flag_tau) 

# RD
rd_effort           <- 0.1                  # share of revenues devoted to innovation
theta_forest        <- 0                    # forest productivity
theta_min           <- -0.2                 # lower truncation point of innovation distribution (for conventional if land degradation is on)
theta_max           <- 0.4                  # upper truncation point of innovation distribution (for conventional if land degradation is on)
theta_min_sust      <- -0.2                 # lower truncation point of innovation distribution for sustainable
theta_max_sust      <- 0.3                  # upper truncation point of innovation distribution for sustainable
iota                <- 2                    # tunes the probability of succesful innovation (and imitation)
agri_growth_penalty <- 0.17                 # tunes the growth penalty for sustainable. 0.03 means 30% less. 

# Imitation
imit_effort         <- 0.05                 # share of revenues devoted to imitation
imit_frac           <- 0.01                 # to be removed?
mu_imit             <- 0.01                 # share of imitated cell productivity in linear combination with self productivity
mu_band             <- 0.01                 # share of best cell productivity amonf those owned in linear combination with self productivity

# Land productivity and deterioration
theta_init          <- 2                    # mean initial productity of different cells 
theta_init_pen_sust <- 0.7                  # penalty in initialization for sustainable (set to 1 if sust=conv)
var_theta_init      <- 1
lambda              <- 0                    # tunes the conventional loss
deg_t               <- 10                   # periods affecting conventional loss

# Soil Deterioration logistic version
lower_asymp         <- 0                                              # the lower asymptote
upper_asymp_conv    <- mean(c(theta_min , theta_max ))*(1)            # upper asymptote of conventional farmers
growth_conv         <- 0.045                                          # loss growth of conventional farmers
start_time_conv     <- 100                                            # starting time. Doesn't change the shape, just shifts the logistic on the right/left. If you want the logistic to be simmetric (entire S) on positive domain, set it equal to time/2
start_time_sust     <- time/4
upper_asymp_sust    <- mean(c(theta_min , theta_max ))*(0.5)          # upper asymptote of sustainable farmers
growth_sust         <- 0.01                                           # loss growth of sustainable farmers
asymp_asym_conv     <- 1                                              # >0 , affects near which asymptote maximum growth occurs. For a flex in the middle, set to 1.
asymp_asym_sust     <- 1 

# Climate Box 
alpha_drought       <- 0.2
beta_drought        <- 4
alpha_flood         <- 0.4
beta_flood          <- 4
flood_frequency     <- 1
spatial_corr_flood  <- 1.2
max_flood_dist      <- 5
droughts_frequency  <- 1
spatial_corr_drought<- 1.2
max_drought_dist    <- 5

# Deforestation
deforestation_prob  <-  1                                                       
forest_theta_gain   <-  0.05
price_deforestation <-  0
time_to_forest      <-  50
def_rho             <-  0.07 #era 0.1
deforest_gain_window<-  1
expected_gain_psi   <-  1 

# Environmental enforcement (command-and-control) not used
Prob_enforcement    <- 0.5
T_enforcement       <- 10
fine_share          <- 0.10

# Climate shocks
time_floods         <- 300
var_flood           <- 0.2
floods_no           <- 1
shocked_cells       <- array(0,dim=c(floods_no,2)); colnames(shocked_cells)    <- c("row","col")  

# --- Land types (only used if flag_land_types==1) ---

# Shares of land types among INITIAL forest cells (world[,,1,p]==0). Must sum to 1.
share_private        <-  0                       # type 1: private land
share_nd             <-  0.5                     # type 2: public undesignated
share_demarcated     <-  0.5                     # type 3: public demarcated

# Type-specific fixed deforestation costs (incurred only if the firm clears)
price_deforestation_private      <- 0
price_deforestation_nd           <- 1
price_deforestation_demarcated   <- 10

# Type-specific enforcement: inspection probability (per period, within window)
Prob_enf_private        <- 0.4
Prob_enf_nd             <- 0.4
Prob_enf_demarcated     <- 0.8

# Type-specific enforcement window (periods after deforestation)
T_enf_private           <- 3
T_enf_nd                <- 3
T_enf_demarcated        <- 10

# Fine rule when flag_enforcement==1: fine as share of profit (t-1), truncated at 0
fine_share_private      <- 0.25
fine_share_nd           <- 0.25
fine_share_demarcated   <- 0.5


# insert cell coordinates for shocked cells (number of rows equal to floods_no)
if(flag_shock_cell==1){
    shocked_cells[1,] <- c(11,7) #max prod
}
if(flag_shock_cell==2){
    shocked_cells[1,] <- c(12,4) #90th percentile
}
if(flag_shock_cell==3){
    shocked_cells[1,] <- c(4,14) #median
}
if(flag_shock_cell==4){
    shocked_cells[1,] <- c(6,1) #10th percentile
}
if(flag_shock_cell==5){
    shocked_cells[1,] <- c(13,13) #min prod
}

# if climate box active, load baseline demand
if(flag_climate==2){
    load("baseline_climate_demand.RData")
}

eps_wage <- 0.1


# if deforestation policy is active
if(flag_def_policy!=0){
    tresh_def_pol <- 0.1
}

# Taxation
if(flag_conv_tax==1|flag_conv_tax==2|flag_conv_tax==3|flag_conv_tax==4|flag_conv_tax==5){
    conv_tax <- 0.01
}

# Government budget
phi <- 1       #Share of the budget going to the public lab