# Is the world warming everywhere? A non-parametric study of climate change

Course project for *Non-Parametric Statistics* (MSc in Mathematical Engineering, Politecnico di Milano, 2023–2024),
supervised by Prof. Simone Vantini.
**Authors:** Simon Trottier & Noé Debrois.

We use 45 years of weather data (1978–2022) from **1,315 stations worldwide** to answer three questions without
assuming any distribution:

1. **Where is the temperature trend statistically significant?** We use permutation tests per station and month, then
   build world maps of adjusted p-values.
2. **How fast is it warming, place by place?** We take regression slopes with bootstrap confidence intervals, and
   spread them to the whole land surface with spatial interpolation.
3. **What happens next?** We forecast with full conformal prediction up to 2050, and look at whether extreme events
   (heatwaves, heavy rain) become more frequent.

<p align="center">
  <img src="images/adjusted_pvalue_july.jpg" alt="World map of adjusted p-values for the July temperature trend" width="800"/>
  <br/><em>Adjusted p-value of a warming trend in July, 1978–2022. Purple and red regions: significant warming. Green: no
  evidence. Dots are the weather stations.</em>
</p>

## Method

**Data.** We place a 1° grid on the globe and keep the nearest [Meteostat](https://meteostat.net) station to each grid
point. That gives 1,315 stations with daily and monthly temperature (min, mean, max) and precipitation. The stations
are dense in North America, Western Europe and West Africa, and sparse in Russia, China and Greenland.

**Significance at station level.** For each station *x* and month *m* we fit Temp<sub>y</sub>(x, m) = a + b·y + ε and
test H₀: b = 0 against H₁: b > 0. The test is a **permutation test** with 500 permutations, on the t-statistic with
cutoff T = max(0, b̂ / SE(b̂)). For precipitation, which can go either way, we use a squared-trend statistic instead.

**From stations to a world map of significance.** We adapt the local inference method of Olsen, Pini & Vantini (2023)
for functional data on manifolds:
- **Weights.** Each station gets weight 1 / (number of stations within about 320 km). Isolated stations then count
  more, which replaces the triangulation of the original method, impossible with stations this irregular.
- **Local p-values.** For every land point of a 1° grid, and for 6 radii from about 320 km to about 3,200 km, we
  compute the permutation p-value of the weighted statistic over the disc.
- **Adjustment.** At each point we take the maximum p-value over all discs that contain it and over all radii. That
  is the adjusted p-value p̃(x) = sup<sub>I ∋ x</sub> p<sub>I</sub>, which controls the error over the whole map.

**Size of the warming.** We take the OLS slope with **bootstrap** reverse-percentile confidence intervals (residual
resampling). The slopes are extended to all land points in two ways:
- *k* nearest neighbours (*k* = 5);
- an inverse-geodesic-distance interpolation within about 2,000 km, weighted by station isolation.

**Forecasts.** We use **full conformal prediction** with linear-regression non-conformity scores, giving 90% prediction
intervals. With only 45 yearly points, full conformal is preferred to split conformal.

**Extreme events.** We take daily maxima above the 95th percentile, look at how they spread over the years, and
compare that with the significance maps.

## Results

- **Warming is not uniform.** The strongest evidence is in Western Europe, the US west and east coasts (above all in
  summer), North Africa, Indonesia and Greenland. Many equatorial and southern regions show no significant trend.
- **Precipitation shows almost no significant change**: its variance is much larger than that of temperature.
- **Forecasts diverge by place.** Two contrasting cases, average June temperature, 90% prediction intervals:

| | 1980 | 2030 | 2040 | 2050 |
|---|---|---|---|---|
| Verona | [18.3, 22.5] °C | [22.9, 26.9] °C | [23.7, 27.9] °C | [24.7, 28.7] °C |
| Cape Town | | [12.5, 14.7] °C | [12.7, 14.9] °C | [12.9, 14.9] °C |

<p align="center">
  <img src="images/conformal_verona_june.png" alt="Conformal prediction band for June temperature in Verona" width="420"/>
  <br/><em>Verona, June: observed averages and conformal prediction band up to 2050.</em>
</p>

- **Extreme heat follows the trend.** Verona, where warming is significant, has had more June heatwave days since
  2000. Cape Town, where it is not, shows no such pattern.

The full report and presentation are in my
[MSc repository](https://github.com/NoeDebrois/MSc-Mathematical-Engineering/tree/main/Courses/Non%20Parametric%20Statistics/Project).

## Files

| File | Language | Role |
|---|---|---|
| `Build_The_DB.ipynb` | Python | Picks the stations on a 1° grid and downloads daily data from Meteostat, one CSV per station. |
| `NPS_pvalues_permtest.R` | R | Permutation test of the trend for each station and month. Exports the observed and permuted statistics. |
| `Bootstrap_NPS_Project.R` | R | Regression slope and bootstrap reverse-percentile confidence interval for each station and month. |
| `Map_creation_Pval.ipynb` | Python | Station weights, local and adjusted p-values on the world grid, folium maps. |
| `Map_creation_Shift.ipynb` | Python | Extends the slopes to the whole land surface (k-NN and distance-weighted) and maps them. |
| `NPS_conformal.R` | R | Full conformal prediction intervals for one station and month (Verona, Cape Town). |
| `Build_Extreme_T.R`, `Build_Extreme_Prcp.R` | R | Days above the 95th percentile of daily max temperature or precipitation, by year. |

The data are not included: `Build_The_DB.ipynb` downloads them again from Meteostat. Paths in the scripts (`your_path`)
must point to the downloaded folder.

**Requirements.**
- Python: `meteostat`, `pandas`, `numpy`, `geopandas`, `global-land-mask`, `folium`, `branca`, `tqdm`.
- R: `dplyr`, `lubridate`.

## Reference

N. L. Olsen, A. Pini, S. Vantini. *Local inference for functional data on manifold domains using permutation tests*, 2023.
