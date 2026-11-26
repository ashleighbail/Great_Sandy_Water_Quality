## Where freshwater meets the sea
### MB5370 Assessment 2: Oral Presentation

For the MB5370 Techniques in Marine Science Assignment 2, Queensland Government monitoring data was used to explore water quality in the Great Sandy Strait during the 2022 floods. The project covered salinity, turbidity and chlorophyll-a at eight stations from 2014 to 2025. It included analysis using RStudio and a five-minute presentation, with figures made in R and a satellite map made in Google Earth Engine.

Start with the [presentation slides](docs/presentation-slides.pdf) for an overview, or open the [R script](code/water_quality_analysis.R) to see the code behind the figures.

#### Repository guide

| File | Description |
|---|---|
| [Great_Sandy_Water_Quality.Rproj](Great_Sandy_Water_Quality.Rproj) | Opens the repository as an RStudio project |
| [code/water_quality_analysis.R](code/water_quality_analysis.R) | Main R script for preparing the monitoring data, calculating summaries and creating the figures |
| [data/GreatSandyStraits_HerveyBay.xlsx](data/GreatSandyStraits_HerveyBay.xlsx) | Queensland Government raw monitoring data |
| [data/water_types.geojson](data/water_types.geojson) | Spatial boundaries for Queensland water-type classifications |
| [data/management_intent.geojson](data/management_intent.geojson) | Queensland spatial layer showing water management intent areas |
| [docs/presentation-slides.pdf](docs/presentation-slides.pdf) | Final presentation |

#### Figures

| File | What it shows |
|---|---|
| [flood_water_quality.png](outputs/figures/flood_water_quality.png) | Main presentation figure showing monthly salinity, turbidity and chlorophyll-a from 2021 to 2023 |
| [turbidity_heatmap.png](outputs/figures/turbidity_heatmap.png) | Annual median turbidity by station, 2014–2025 |
| [chlorophyll_heatmap.png](outputs/figures/chlorophyll_heatmap.png) | Annual median chlorophyll-a by station, 2014–2025 |
| [chlorophyll_spatial.png](outputs/figures/chlorophyll_spatial.png) | Median chlorophyll-a and the interquartile range at each station |
| [chlorophyll_objectives.png](outputs/figures/chlorophyll_objectives.png) | Station chlorophyll-a percentiles compared with Great Sandy Strait reference values |
| [site_map.png](outputs/figures/site_map.png) | Map of the eight monitoring stations |
| [site_map_inset.png](outputs/figures/site_map_inset.png) | Station map with a Queensland inset showing the location of the Strait |

#### Data source

The field measurements come from the [Queensland Government’s Great Sandy Straits ambient estuarine water quality monitoring dataset](https://www.data.qld.gov.au/dataset/central-queensland-ambient-estuarine-water-quality-monitoring-data/resource/9c040a91-3970-44f0-b8cf-d62b1d169cfa).
