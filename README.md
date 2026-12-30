# AgriLOVE model: Amazon deforestation extension

Code for the undergraduate thesis "Economic drivers of land use change in the
Brazilian Amazon: An agent-based approach", by Bernardo de Carvalho Frankenberg
(FEA-USP). This work is an attempt to bring the agriLOVE model closer to the Brazilian
reality, in a stylized setting inspired by the Amazon.

## Attribution
This repository is a fork of [agriLOVE](https://github.com/CoMoS-SA/agriLOVE),
the agent-based model introduced in:

> Coronese, M., Occelli, M., Lamperti, F., & Roventini, A. (2023). AgriLOVE:
> Agriculture, land-use and technical change in an evolutionary, agent-based
> model. *Ecological Economics*, 208, 107756.
> https://doi.org/10.1016/j.ecolecon.2023.107756

The original code belongs to its authors.

## Main extensions
- Capital-producing sector and agricultural mechanization
- Land grabbing
- Policy instruments: public agricultural innovation lab,
  command-and-control enforcement, zero-deforestation commitment

Some original files were also reformatted.

## How to run
1. Open `agrilowe.Rproj` in RStudio.
2. Install the packages:
   `install.packages(c("purrr", "tictoc", "truncnorm", "rmarkdown"))`
3. Run `main.R`.
The default settings use 50 Monte Carlo runs of 500 periods each.

## Calibration
See `calibration_morris.R`, `calibration_nolh.R` and `calibration_SMM.R`.
