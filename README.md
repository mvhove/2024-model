# The Hudson Line's 2024 Presidential Election Model

This is the model behind [The Hudson Line's 2024 forecast](https://hudsonline.me/p/2024-election-model-the-hudson-line).

National polls and a handful of fundamentals go into an elastic net trained on past elections, which gives an expected national margin for each day. The simulation then combines that with state polling averages, each state's lean and elasticity, and some random error by region, 1,000 times a day.

Run everything from the top of the repo:

```sh
nix-shell
Rscript variables/add_poll.R          # type in a poll, add "biden" for before he dropped out
Rscript variables/fuse.R              # merge each state's 2-way and 5-way polls
Rscript variables/averages.R          # national averages, add a state code for one state
Rscript fundamentals/elastic_net.R
Rscript monte_carlo/monte_carlo.R
Rscript monte_carlo/summary.R
```

Nothing in here writes `fundamentals/2024.csv` or `reference/state_avgs.csv`, which hold the daily numbers those last three steps read. The simulations aren't seeded, so running them again replaces the originals in `monte_carlo/simulation_raw` with slightly different numbers.

The polled state margins come out too large because of a bug in `monte_carlo.R`. It was there during the election, I've left it as-is for archival purposes.
