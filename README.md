# Retail fuel pricing in Argentina

Code for my M.A. thesis in Economics at Universidad de San Andrés, *When the State Competes: Ownership, Market Power, and Market Failure in Argentina's Retail Gasoline Market* (advisors: M. Florencia Gabrielli and Manuel Willington). Work in progress. The panel, the covariates and the estimation sample are built. The demand estimation runs, but its price instrument fails the test the analysis plan sets for it, and the supply step is not in this repository yet.

YPF is the largest fuel retailer in Argentina. It was renationalized in 2012, and governments of different signs have leaned on it to hold pump prices down. The thesis asks how far YPF's prices depart from profit maximization, under which administrations, what that cost the firm in forgone margin, and how much of it reached consumers. I am estimating a random-coefficients logit demand for gasoline, with diesel as a separate system, and I will estimate a supply side in which YPF maximizes profit plus a weight $\lambda$ on consumer surplus, comparing YPF with private brands that face the same costs in the same markets.

The design is described in [docs/research_proposal.md](docs/research_proposal.md). The choices fixed before estimating the model are recorded in [docs/analysis_plan.md](docs/analysis_plan.md), and what is still undecided about the data, with the evidence and the rule I am considering for each, in [docs/open_issues.md](docs/open_issues.md) and in the [open issues](https://github.com/Lujanpuchot/fuel-pricing-argentina/issues).

This repository contains the data work the estimation builds on: the station-level panel, the geocoding of stations, spatial and market-level covariates, and the descriptive analysis. It also contains the scripts that build the estimation sample and the code of the demand estimation.

![YPF's price gap against the private brands, by pricing regime](docs/figures/ypf_private_gap_by_government.png)

*Pre-tax price of YPF against the large private brands, compared within the same locality and month, so the gap is not driven by where each brand sits. The thick line is the mean of each period; the faint one is the median across localities, month by month. The axis is cut at -11.5 percent, and the faint line goes below it in some months of 2008-2009 and of 2011-2012. The band is the mean across localities plus or minus 1.96 standard errors. Periods are labelled by what the government did with pump prices, and coloured by whether it set them. In regular gasoline YPF is 2.1 and 3.3 percent below the large private brands in the two administered periods before 2016 and 1.7 percent above them in 2016-2019. In the three periods from August 2019 YPF's gasoline price is 0.6 percent above theirs, then 0.5 and 0.6 percent below, and each of the three bands includes zero ([-0.19, 1.39], [-1.10, 0.12] and [-1.26, 0.04]). In diesel YPF is 1.3 to 5.9 percent below in five periods and 0.2 percent below in 2016-2019, where the band, [-0.97, 0.48], includes zero. Ownership and policy cannot be separated here, since YPF was privately owned only in years when prices were also being negotiated with the government, which is why the thesis identifies the weight on consumer surplus from the pricing conditions rather than from this comparison. The block coloured as left to the firms runs from January 2016 to July 2019, and 21 of its 43 months come before the deregulation of October 2017. The block also contains the freeze agreed in May 2018. The unbranded outlets, not drawn, sit above the large private brands in every period, by 0.6 to 4 percent. Drawn by `code/figure_readme.R`.*

## Why this case

Governments own firms that compete with private ones in fuel, electricity, banking and air travel across much of the world, and the standard defence of that ownership is that a state firm disciplines the market from inside. The claim is easy to make and hard to check, because it needs the firm's objective, and the objective is what economists usually assume rather than measure. The empirical literature has mostly looked at public monopolies, or at a public option entering a market, where the comparison with a private firm in the same conditions is not available.

Argentina's retail fuel market offers that comparison. YPF sells a little over half the gasoline and diesel bought at the pump and competes product by product, street by street, with Shell, Axion and Puma under the same costs and the same taxes. It was privately controlled until 2012 and state-controlled after, inside a single panel, and prices were administered in some years and free in others. The same firm, the same markets, ownership and regulation moving on different dates: enough to ask whether the firm prices differently because of who owns it, and how much that is worth to the people who buy from it.

Ownership and the pricing regime changed on different dates, so the period shows each of them move while the other stays fixed. Prices were administered both while Repsol controlled YPF and after the state took it over in 2012, so ownership moves with the regime held fixed; the state kept the company through the deregulation of 2017-2019, so the regime moves with ownership held fixed. The case the period does not contain is a privately controlled YPF facing free prices. Three of the four cells are observed and the fourth is not, which is why the front-page figure is read as a description and not as an identification.

## What the thesis answers

The questions of the thesis depend on one parameter. Write YPF's objective as profit plus $\lambda$ times consumer surplus; its margin is then $(1-\lambda)$ times the margin a pure profit maximizer would charge with the same demand and the same cost. Five questions follow, and the thesis is the attempt to answer them:

1. **Does YPF give up margin, and how much?** Private brands in the same markets are the benchmark.
2. **Is it the government or is it ownership?** $\lambda$ will be estimated for each administration, and the two changed on different dates.
3. **Where does it happen?** Departments where YPF is the only brand, against those where it competes.
4. **Through which channel?** The pump price at the stations YPF prices itself, or the wholesale price charged to the dealers who price their own.
5. **What is it worth, and to whom?** The margin given up and the part of it that reaches consumers, in pesos per litre, against a counterfactual in which YPF maximizes profit and the private brands re-optimize.

## What it does not answer

Regulation enters as context: it defines the periods and is described, not given a parameter of its own. Whether state control and price regulation are substitutes or complements therefore stays open. It is filed as an [issue](https://github.com/Lujanpuchot/fuel-pricing-argentina/issues) rather than promised here.

An earlier design split the discount between YPF and its dealers with a Nash-in-Nash bargaining model. The wholesale data rejected its prediction before I estimated anything: the wholesale gap between YPF and the private brands is widest under regulation, about 5 percent, and narrows to about 2 percent in the windows when prices were free, which is the reverse of what the model implied. The code for that comparison is not in this repository. No bargaining model is estimated. What is left of it is a descriptive decomposition of where YPF's discount sits in the chain, and the contract rules that say whose pricing condition applies to each station.

## What the thesis adds

The thesis adds three things. The weight $\lambda$ will be estimated rather than assumed or tested on a grid, and estimated separately for each government, so "was the company used to hold prices down" will become a number per administration with a band around it. Cost is measured outside the model, in layers, because recovering it by inverting the pricing condition would drive $\lambda$ to zero by construction. And the estimates will be expressed in pesos per litre: how much margin YPF gave up, and how much of it reached consumers once the private brands are allowed to re-optimize against a YPF that no longer holds its price down.

## Where YPF is the only brand

A second question the panel answers without a model: what does a brand do where it has no rival? Single-brand departments are common in the periphery, and most of them are YPF's. In 2024, 82 of the 441 departments with an outlet were served by one brand and 55 of those were YPF's; the proportion barely moves over the period, staying between 64 and 70 percent in every year. A department counts as served by one brand when every outlet that sells to the public in it has the same brand. Each outlet takes the brand it reported in most months of the year, and unbranded outlets count as one brand.

Take each outlet's pre-tax price as a deviation from the average of its province and product, and compare, for one brand, the departments where it competes with those where it is the only one. The difference is what that brand charges for being alone.

| 2024 | Competing | Alone | Premium |
|---|---:|---:|---:|
| Large private brands | +1.0% | +5.3% | **+4.3 pp** |
| YPF | -0.2% | -0.2% | **0.0 pp** |

In 2024 a large private brand alone in its market charges 5.3% above its province, 4.3 points more than where it faces rivals. YPF charges what it charges anywhere else.

The other years look the same for YPF. Its premium stays flat around zero every year of the period, between -2.8 and +1.6 points and averaging +0.2, and it does so under Repsol as much as under the state. YPF is the only brand in 54 to 64 departments a year. Where YPF is alone, it does not price as a monopolist.

The size of the private premium swings: +6 points in 2008-10, -6 in 2017, when deregulated private brands charged *less* where they were alone, +7 in 2022, +4.3 in 2024. A large private brand is the only brand in 6 to 12 departments a year, because the captive periphery is mostly YPF's. Pooled over 2005-2024 the difference between the two brands is 0.9 points and not significant (t = 0.76).

This is the descriptive side of what the model is for. A flat monopoly premium is consistent with a firm that puts weight on consumer surplus, but it is also consistent with a firm that prices near-uniformly across the country for reasons of its own, as retail chains often do. Telling the two apart needs the demand system, which is why the captive-versus-competitive contrast is a secondary result in the [analysis plan](docs/analysis_plan.md) and carries a band. The figures behind these numbers are in the thesis, not in this repository.

## Data

The main source is the monthly price and volume report that fuel outlets file with the Secretaría de Energía (Energy Secretariat) under Resolution 1104/2004. The unit of observation is outlet × product × sales channel × month, from December 2004 to December 2024, for the 23 provinces and the City of Buenos Aires: 5.35 million raw records from 9,274 outlets. The analysis panel keeps 5.05 million records from 9,214 outlets, 8,722 of which sell to the public. The wholesale dataset generated by the same resolution is used for dispatch plants and wholesale prices.

Volumes are in cubic metres and prices in nominal pesos per litre, both as reported by the outlet; the thresholds in the cleaning scripts are in those units.

The rest comes from public sources: the government's georef API, OpenStreetMap/Nominatim and the kilometre posts of the national highway agency (geocoding); INDEC population projections, the 2022 census and the 2017-18 household expenditure survey; registered wages and employment by department from CEP-XXI and OEDE; the Energy Secretariat's downstream tables (sales by company, refinery runs, fuel imports); Brent and US Gulf Coast gasoline prices from FRED; and the official exchange rate from the Central Bank.

Raw and intermediate files add up to about 10 GB and are not part of the repository. The locality-to-department crosswalk, which was built once and corrected by hand, is in [data/](data/), together with a note on where each external source comes from.

## Repository layout

```
run_all.R                     runs the numbered R scripts below, in order
code/
  00_config.R                 where the data are
  01_build_panel.R            joins the six raw files
  02_clean_volume.R           parses volume, drops implausible values
  03_clean_prices.R           drops corrupt prices
  04_deduplicate.R            removes duplicate records
  05_business_type.R          infers the type of each outlet
  06_markets.R                locality -> department, the market of the model
  07_geocode_stations.R       coordinates for every outlet
  08_station_variables.R      rivals, distances, highway and border indicators
  09_market_data.R            population, wages, prices and costs by market
  10_descriptives.R           tables and figures
  11_demand_sample.R          the product-market file the demand model needs
  12_estimation_sample.R      joins the market and station variables onto it
  refinery_shock.py           the price instrument, from refinery runs and distance
  13_estimation.py            demand in PyBLP, and the markups the supply step needs
  demand_data.py              sample preparation and first stage for 13_estimation.py
  figure_readme.R             the figure on the front page and the Brent figure in docs/figures, in English
  diagnostics_data_quality.R  distributions of volume after script 2 and of prices before script 3
data/                         the crosswalk, the geocoding reference tables and the 20-F extract
docs/
  research_proposal.md
  analysis_plan.md
  open_issues.md
  figures/
tests/                        tests of demand_data.py and refinery_shock.py
requirements.txt              the Python packages the estimation needs
```

Each script reads the file the previous one wrote and saves its own, so the pipeline can be picked up where it stopped instead of rebuilt from the raw files every time.

### 1. Building the panel: `01_build_panel.R` to `06_markets.R`

| Script | What it does | Saves | Rows after |
|---|---|---|---:|
| `01_build_panel.R` | Joins the six raw files, harmonizes period and variable names | `eess_all_rawbind_2` | 5,346,549 |
| `02_clean_volume.R` | Parses volume, sets implausibly large values to missing, drops records with missing or negligible volume | `eess_all_cleaned3_cut` | 5,289,163 |
| `03_clean_prices.R` | Drops records with extreme pre-tax prices | `eess_all_cleaned4_cut` | 5,287,478 |
| `04_deduplicate.R` | Removes the copies of a key when every row of the key, or every row of the key within one source file, carries the same values. Otherwise every row is kept, exact copies of a line included | `eess_all_cleaned5_cut` | 5,054,907 |
| `05_business_type.R` | Infers the type of outlet from the products it sells and harmonizes it over time | `eess_all_cleaned7_alternative_sinceappearance` | 5,054,907 |
| `06_markets.R` | Assigns every locality to a department and adds that column to the panel | `..._con_crosswalk` | 5,054,907 |

The files are numbered in the order they are written, and `_cut` marks the steps that drop records rather than only flagging them. Each one is a `.rds` in the interim folder, so the pipeline can restart at any step. The last row is the analysis panel.

Departments are the markets of the demand model: 1,398 localities over 457 departments, with the City of Buenos Aires as a single market. Localities are too fine a unit, since 43.9% of them are served by a single brand; with departments that falls to 17.9%, and the share of stations sitting in a single-brand market goes from 11.5% to 2.0%. These shares are for 2024 and count each unbranded station as its own firm. With that count 79 of the 441 departments have a single brand. The 82 above count unbranded outlets as one brand. The crosswalk is in [data/](data/), so this step runs without calling the API.

`diagnostics_data_quality.R` describes volume as `02_clean_volume.R` leaves it and the three price variables before `03_clean_prices.R` drops the records with extreme pre-tax prices. It does not modify the panel and `run_all.R` does not call it. The volume thresholds are derived inside `02_clean_volume.R` and the price thresholds inside `03_clean_prices.R`.

### 2. Geocoding: `07_geocode_stations.R`

The source has addresses but no coordinates. `07_geocode_stations.R` runs as a cascade, each section taking on what the previous ones could not place: the georef API and Nominatim on the street address, a structured Nominatim search for the urban addresses that failed, the centroid of the locality for the rest, an audit of the matches that landed in the wrong town because of common street names, kilometre posts for addresses of the form "Ruta 9 km 412", and the coordinates the Energy Secretariat publishes, which fill the stations still without an exact location and leave the exact ones alone.

Every coordinate carries a precision label, and the label is what makes the file usable: 88.6% of stations end up with an exact location, 10.1% with the centroid of their locality, 0.9% with the centroid of their department, and 27 with none. The variables that need real distances, such as nearby rivals, use only the exact ones.

### 3. Station variables: `08_station_variables.R`

The number of nearby rivals, distance to the nearest refinery and to the refinery and dispatch plant of the station's own brand, distance to the border, a geometric on-highway indicator based on the OSM trunk network, and station amenities. Each section writes its own file and none of them modifies the panel. The estimation sample uses the rival distances and counts and the distance to the nearest refinery so far.

### 4. Market data: `09_market_data.R`

Population by department and year, wages and employment by department and month, a consumer price index that chains the San Luis provincial index between December 2005 and November 2016, because the official national index is not reliable over the years INDEC was intervened, Brent, the exchange rate, downstream sales and imports, moments from the household expenditure survey, and an upstream unit cost built in layers (crude, refining, biofuel blending). Most of these parts download their source data and cache it; the Energy Secretariat tables, the 2022 census counts and the biofuel price tables are the exception and have to be there already.

### 5. Descriptives: `10_descriptives.R`

Market structure and brand shares, the YPF-private price gap, volumes and reporting gaps, station characteristics, and the pre-tax pump price against crude, US Gulf Coast gasoline and import parity. Its fifth section writes the series behind the last of these, which `figure_readme.R` draws as `docs/figures/pump_price_vs_brent.png`: it puts the pre-tax pump price next to the international benchmark, which is worth having in the thesis as context but reads as a margin when it is not one, since YPF refines domestic crude that was priced well below Brent in several of these years.

## Some things the data required

**Records that share a key are mostly not duplicates.** `04_deduplicate.R` removes only the ones whose substantive values are identical. After that, 65,155 records still share an outlet-product-channel-month key. Of these, 72.9% are in keys with a taxed and a tax-exempt line, 16.3% are in keys where some row has the exemption flag missing, almost all from 2004 to 2009, and 10.2% are conflicting reports, almost all diesel and most of them from 2009 to 2011. The code behind these counts is not in this repository. For the model sample the plan is to collapse each cell to one record, adding volumes and weighting prices by volume.

**The volume tail has two separate causes.** Compressed natural gas carries implausibly large values that no percentile rule handles well, so `02_clean_volume.R` sets floors by product family instead. For gasoline and diesel a tail survives into the descriptives, and looking at it outlet by outlet it is not one problem but two. Thirty-two outlets, 0.4% of the total, report volumes about a thousand times too large in nearly every month they appear: their median outlet-month is 83,630, which divided by a thousand is 84, an ordinary outlet. They look like litres reported where the form asks for cubic metres, and they account for 8.1% of total volume. Another ninety outlets report normal volumes with occasional spikes, which is what a bulk delivery misclassified into the retail channel looks like. The code behind these counts is not in this repository.

The two need different treatment, since rescaling recovers the first group and only trimming helps with the second. Neither is done in the panel yet. For its quantity figures, section 3 of `10_descriptives.R` leaves out every outlet-product-month above 3,000 m³, which brings annual volume of the two focal products to 6.9-12.2 million m³ in 2005-2024, against more than 222 million in 2024 with those rows in, but that cap is descriptive only and drops both groups alike. For the model sample, the analysis plan divides the volumes of the first group by a thousand, which is not applied yet. The rule that flags those outlets and the cap for the second group are still open; the candidates are in [docs/open_issues.md](docs/open_issues.md).

**One stretch of the volume cleaning had been lost** and was rewritten from the saved intermediate files. It reproduces them exactly: same rows, columns, total volume and missing values.

## Running the code

The scripts were written in R 4.5 and use `data.table`, `fs`, `readxl`, `openxlsx`, `ggplot2`, `scales`, `knitr`, `sf`, `rnaturalearth`, `jsonlite`, `httr` and `pdftools`. Section 5 of `08_station_variables.R` also needs `rnaturalearthhires`, installed with `install.packages("rnaturalearthhires", repos = "https://ropensci.r-universe.dev")`.

The scripts look for the data folder on their own (see `code/00_config.R`); on another machine, set `FUEL_DATA_ROOT` to it, for example in `~/.Renviron`. `Rscript --vanilla` does not read `~/.Renviron`, so with that option set the variable in the shell. Then, from the repository root, run

```
Rscript run_all.R
```

or the scripts one at a time, in order. Geocoding is slow because Nominatim allows one request per second; set `FUEL_CONTACT_EMAIL` so that those requests identify you, as its usage policy asks.

The demand estimation runs in Python 3.10 or later, on the file `12_estimation_sample.R` writes:

```
pip install -r requirements.txt
python code/refinery_shock.py
python code/13_estimation.py --markets 500
```

`refinery_shock.py` builds the price instrument; without it the estimation still runs, on the other instruments and from 2004. `--markets` estimates on a random subsample of markets. The full sample takes hours, so that is the way to try a change first. `python code/13_estimation.py --help` lists the other options, and `python -m unittest discover tests` runs the tests of the data preparation and of the instrument, which need neither PyBLP nor the data.

How far this goes without my working folder: scripts 1 to 6 need only the six raw files, which come from public databases ([data/](data/) says where), and rebuild the analysis panel from scratch. Script 7 needs those plus the two reference tables in `data/`, which are included. Scripts 8 to 10 and 12 read a handful of tables that were assembled by hand from public sources and are not redistributed here; [data/](data/) lists them and says what each one is for. One of them, `bio_precios_completado.csv`, has a fallback that lets the script finish with a substituted value instead of stopping, and the substitution is recorded in the output.

Variable names follow the source data and are in Spanish. Some of the names the code creates are in Spanish too, or mix the two languages. Comments are in English.

## Status

The panel, the geocoding and the market covariates are done, and so is a first version of the descriptive and event evidence. The event studies will be run again once the data problems below are corrected, and their code is not in this repository. The estimation sample is done too: `11_demand_sample.R` assembles the product-market file and `12_estimation_sample.R` joins the market and station variables onto it, 214,463 products over 34,484 gasoline markets.

Demand is what I am estimating now. `13_estimation.py` fits an IV logit as a benchmark and the random-coefficients model from several starting values, optionally re-solved with approximate optimal instruments, and writes the markups the supply side needs together with the diagnostics: first-stage strength, convergence and elasticities. Firms are the companies that own the brands, so a chain that was rebranded is one firm under both flags. It runs end to end on a random subsample of 500 markets. With the default draw both random coefficients are estimated at zero, which leaves the logit, and the random-coefficients model has not been run on the full sample yet. The proposal also lets price sensitivity vary with income and across regions, which is not in the code yet.

The price instrument is still open. `refinery_shock.py` builds the refinery supply shock of the analysis plan, and the shock fails the test the plan sets for it: on its own, its effective first-stage F is 1.8 in the pooled 2010–2024 sample and between 0.03 and 7.4 by government period, with the expected negative sign in three of the six. The two strongest periods, 2016–2019 and 2024, are the two in which the plan allows for months of free prices. With every instrument, the IV logit on the full sample still gives a price coefficient of the wrong sign (4.5, standard error 1.0), so the markups cannot be used yet. The supply step, which compares these markups with margins over the cost built in `09_market_data.R`, is not in this repository yet.

The decisions about the data that are still open are listed in [docs/open_issues.md](docs/open_issues.md), with the evidence behind each one. The one that blocks the quantity side is the group of outlets that report volume in litres. Since market size is taken from the same quarter of other years, those outlets and the occasional spikes show up as markets that sold more than their size, and 993 of 35,652 markets are dropped for that until the rescaling is applied. The gasoline volume that `11_demand_sample.R` reads is 45, 112 and 173 million m³ in 2022, 2023 and 2024, against about 10 million a year in 2010-2014.

Alongside this I want to look at fuel taxes. They changed many times between 2004 and 2024, by law and by decree, and several increases were postponed. Whether YPF passed those changes to the pump as fully and as fast as the private brands did is a comparison the panel supports directly, without the demand model, and a second way of asking how far YPF's prices follow its costs.

## On the code

The research is mine: the questions, the model, the choices about the data and what to conclude from it. The scripts here were rewritten with Claude Code from the working versions I had in Spanish, which is also how the documentation was drafted. Run on the same raw files, scripts `01` to `06` give the same panel that my original scripts had saved. I have not repeated that comparison for the later scripts. Where the code departs from the originals, it is because a path was generalized or a bug was fixed, and the commit that made the change says which.

## Use

© 2026 María Luján Puchot. All rights reserved. The code is published so that it can be read, not reused: please write to me before using any part of it. The files under `data/` that come from public sources keep the licenses of their own publishers, which `data/README.md` records.

María Luján Puchot, Universidad de San Andrés
