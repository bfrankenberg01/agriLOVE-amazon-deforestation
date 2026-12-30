# Alterações: setor doméstico de bens de capital

## Estrutura nova
- Removido o passeio aleatório exógeno de `rK`.
- Criado um setor monopolista doméstico em `capital_sector.R`.
- O preço do capital agora segue `rK_t = (1 + mu_cap) * wage_t / B_cap_t`.

## Inovação do setor de capital
- A produtividade do monopolista (`B_cap`) evolui com P&D financiado por uma fração fixa do lucro passado (`phi_RD_K`).
- A probabilidade de sucesso segue `1 - exp(-zeta_RD_K * RD_t^K)`.
- Em caso de sucesso, `B_cap` aumenta por um ganho proporcional uniforme entre `B_gain_min` e `B_gain_max`.

## Capital das firmas agrícolas
- `K` passou a representar o estoque instalado ao fim do período.
- Criados `K_avail`, `K_desired` e `I_order`.
- O capital produtivo usado em `t` é apenas `K_avail_t = (1-delta_K) K_{t-1}`.
- O investimento desejado é `I_t = max(0, K_desired_t - K_avail_t)` e só vira capital produtivo em `t+1`.

## Custos e lucros
- A produção agrícola usa `K_avail`, não o pedido do próprio período.
- O custo corrente das fazendas passou a cobrar `rK * I_order` em vez de `rK * K`.
- O monopolista liquida sua receita e lucro após observar a demanda agregada por investimento.

## Arquivos modificados
- `main.R`
- `declarations.R`
- `parameters.R`
- `initialization.R`
- `spatial_initialization.R`
- `inputs.R`
- `production_farm.R`
- `profit.R`
- `data_wrangling.R`
- novo arquivo: `capital_sector.R`
