#DECLARATIONS

#Four-dimensional arrays (cell level)
world               <- array(0, dim = c(x,y,time,mc))       # owners location
RDint               <- array(0, dim = c(x,y,time,mc))       # RD innovation expenses
cost                <- array(0, dim = c(x,y,time,mc))       # unit cost
profit              <- array(0, dim = c(x,y,time,mc))       # profits
output              <- array(0, dim = c(x,y,time,mc))       # output/yield
pot_output          <- array(0, dim = c(x,y,time,mc))       # output before flood
output_lost         <- array(0, dim = c(x,y,time,mc))       # output lost due to floof
sales               <- array(0, dim = c(x,y,time,mc))       # sales 
exp_demand          <- array(0, dim = c(x,y,time,mc))       # expected demand allocated to each cell (debug)
Ratio               <- array(0, dim = c(time,mc))           # common K/L ratio used in inputs (Ratio_t = K/L)
wealth              <- array(0, dim = c(x,y,time,mc))       # liquid assets
RD_scaling          <- array(0, dim = c(x,y,time,mc))       # RD innovation expenses compared to max spender
theta               <- array(0, dim = c(x,y,time,mc))       # land productivity
K                   <- array(0, dim = c(x,y,time,mc))       # installed capital stock carried to end of period
K_avail             <- array(0, dim = c(x,y,time,mc))       # productive capital available at the beginning of period t
K_desired           <- array(0, dim = c(x,y,time,mc))       # desired capital implied by target K/L ratio
I_order             <- array(0, dim = c(x,y,time,mc))       # investment ordered in t and delivered in t+1
revenues            <- array(0, dim = c(x,y,time,mc))       # revenues
tot_cost            <- array(0, dim = c(x,y,time,mc))       # total costs
sales_growth        <- array(0, dim = c(x,y,time,mc))       
agri                <- array(0, dim = c(x,y,time,mc))       # type of agriculture employed
gain                <- array(0, dim = c(x,y,time,mc))       
loss                <- array(0, dim = c(x,y,time,mc))       
L                   <- array(0, dim = c(x,y,time,mc))       # labor
unfilled_demand     <- array(0, dim = c(x,y,time,mc))       # unfilled demand
IMM                 <- array(0, dim = c(x,y,time,mc))       # land productivity of imitated cell
IMint               <- array(0, dim = c(x,y,time,mc))       # RD imitation expenses
IM_scaling          <- array(0, dim = c(x,y,time,mc))       # RD imitation expenses compared to max spender
price_land          <- array(0, dim = c(x,y,time,mc))       # price of land
reborn              <- array(0, dim = c(x,y,time,mc))       
unshocked_price_land<- array(0, dim = c(x,y,time,mc))       # price of land before iid no-memory shock
lab_share_cost      <- array(0, dim = c(x,y,time,mc))       # labor share of total costs
land_share_cost     <- array(0, dim = c(x,y,time,mc))       # price of land share of total costs
pos_loss            <- array(0, dim = c(x,y,time,mc))       # position in the land degradation process
flood_shock         <- array(0, dim = c(x,y,time,mc))       # 1 if central position of flood
droughts_shock      <- array(0, dim = c(x,y,time,mc))
theta_lost          <- array(0, dim = c(x,y,time,mc))
theta_band          <- array(0, dim = c(x,y,time,mc))
tax                 <- array(0, dim = c(x,y,time,mc))
subs                <- array(0, dim = c(x,y,time,mc))
land_type           <- array(NA_integer_, dim = c(x, y,mc))

# Land grabbing states
grabbed_land        <- array(0, dim = c(x,y,time,mc))       # 1 if cell is under grabbing state G
grab_age            <- array(0, dim = c(x,y,time,mc))       # number of periods already spent in state G
lg_embargo          <- array(0, dim = c(x,y,time,mc))       # 1 if cell is embargoed after failed land grabbing
lg_embargo_age      <- array(0, dim = c(x,y,time,mc))       # age of land-grabbing embargo

mkt_share_growth<- array(0, dim = c(x,y,time,mc))

# Producer tri-dimensional arrays
p_pot_output        <- array(0, dim = c((x*y),time,mc))     # output before flood
p_output            <- array(0, dim = c((x*y),time,mc))     # output
p_cost              <- array(0, dim = c((x*y),time,mc))     # unit cost
p_sales             <- array(0, dim = c((x*y),time,mc))     # sales
p_revenues          <- array(0, dim = c((x*y),time,mc))     # revenues
p_tot_cost          <- array(0, dim = c((x*y),time,mc))     # total costs
p_profit            <- array(0, dim = c((x*y),time,mc))     # profits
p_wealth            <- array(0, dim = c((x*y),time,mc))     # liquid assets
existing_producers  <- array(0, dim = c((x*y),time,mc))     # equal to 1 if producer owns at least one property
p_sales_growth      <- array(0, dim = c((x*y),time,mc))     
mkt_share           <- array(0, dim = c((x*y),time,mc))     # market shares
p_unfilled_demand   <- array(0, dim = c((x*y),time,mc))     # unfilled demand
p_unfilled_demand_lab <- array(0, dim = c((x*y),time,mc))   # unfilled demand for labor
fitness             <- array(0, dim = c((x*y),time,mc))     # replicator dynamics fitness
cost_share_fitness  <- array(0, dim = c((x*y),time,mc))     # cost shares of fitness
n_property          <- array(0, dim = c((x*y),time,mc))     # number of owned cells
p_bankrupt          <- array(0, dim = c((x*y),time,mc))     # equal to 1 if producer goes bankrupt
p_L                 <- array(0, dim = c((x*y),time,mc))     # producer labor
ban_until           <- array(0, dim = c((x*y),mc))          # firm-level moratorium end date (0 means not punished)

# Vectors of length t
forests             <- array(0, dim = c(time,mc))
food_price          <- array(0, dim = c(time,mc))
active_producers    <- array(0, dim = c(time,mc))
demand              <- array(0, dim = c(time,mc))
demand_noise        <- array(0, dim = c(time,mc))
wage                <- array(0, dim = c(time,mc))
bankrupt            <- array(0, dim = c(time,mc))
mkt_iter            <- array(0, dim = c(time,mc))
supply              <- array(0, dim = c(time,mc))
excess_demand       <- array(0, dim = c(time,mc))
innovators          <- array(0, dim = c(time,mc))
imitators           <- array(0, dim = c(time,mc))
gain_public         <- array(0, dim = c(time,mc))
public_budget       <- array(0, dim = c(time,mc))
RD_public           <- array(0, dim = c(time,mc))
innovators_public   <- array(0, dim = c(time,mc))
num_floods          <- array(0, dim = c(time,mc))
num_droughts        <- array(0, dim = c(time,mc))
forest_gone         <- array(0, dim = c(time,mc))
wastelands          <- array(0, dim = c(time,mc))
agri_share_def      <- array(0, dim = c(time,mc))
sum_tax             <- array(0, dim = c(time,mc))

forest_gone_firms <- array(0, dim = c(time, mc)) # Novo
forest_gone_lg <- array(0, dim = c(time, mc)) # Novo

# Counters
sales_counter       <- array(0, dim = mc)
bankrupt_counter    <- array(0, dim = mc)
rebound_counter     <- array(0, dim = mc)
switch_counter      <- array(0, dim = mc)
abandon_counter     <- array(0, dim = mc)

# Miscellaneous
init_land                        <- array(0, dim = x*y)
p_bidding                        <- array(0, dim = x*y)
switcher                         <- array(0, dim = c((x*y),mc))
mkt_share_cell_on_sale           <- array(0, dim = c((x*y),2))   # legacy matrix kept for compatibility
colnames(mkt_share_cell_on_sale) <- c("ms","sold")
cells_on_sale_meta               <- array(0, dim = c((x*y),4))   # metadata for local auction pool
colnames(cells_on_sale_meta)     <- c("origin","seller_id","ms","sold")
cells_on_sale_LG                 <- array(0, dim = c((x*y),4,mc))
dimnames(cells_on_sale_LG)       <- list(NULL, c("row","col","active","sold_this_period"), NULL)

auction_paid_price               <- array(NA_real_, dim = c((x*y*time),4,mc))
dimnames(auction_paid_price)     <- list(NULL, c("row","col","time","price_paid"), NULL)
auction_paid_n                   <- array(0, dim = mc)

cap_share_cost       <- array(0, dim = c(x,y,time,mc))
p_K                  <- array(0, dim = c((x*y),time,mc))
p_K_avail            <- array(0, dim = c((x*y),time,mc))
p_K_desired          <- array(0, dim = c((x*y),time,mc))
p_I                  <- array(0, dim = c((x*y),time,mc))
rK                   <- array(0, dim = c(time,mc))
B_cap                <- array(0, dim = c(time,mc))
cap_unit_cost        <- array(0, dim = c(time,mc))
cap_profit           <- array(0, dim = c(time,mc))
cap_revenues         <- array(0, dim = c(time,mc))
cap_RD               <- array(0, dim = c(time,mc))
cap_labor            <- array(0, dim = c(time,mc))
cap_innovators       <- array(0, dim = c(time,mc))
cap_investment_demand <- array(0, dim = c(time,mc))

# Environmental enforcement bookkeeping
forest0_mask         <- array(FALSE, dim = c(x,y,mc))
last_deforest        <- array(NA_integer_, dim = c(x,y,mc))
enf_inspected        <- array(0, dim = c(time,mc))
enf_detected         <- array(0, dim = c(time,mc))
enf_seized           <- array(0, dim = c(time,mc))
enf_fines_paid       <- array(0, dim = c(time,mc))