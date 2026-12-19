# Spectral Index Analysis and Land Cover Classification of Mojokerto Regency

Spatial Programming final project. Sentinel-2 L2A imagery acquired on 14 September 2026 is processed in R to compute NDVI, NDBI, NDWI, and NDCI, classify land cover into four classes (vegetation, buildings, water, and clouds), and summarise the indices for each district (*kecamatan*).

**GitHub Repository:** [5016241002-5016241005_Spatial-Programming-EAS-Project](https://github.com/Dndymrr/5016241002-5016241005_Spatial-Programming-EAS-Project)

**Authors:**
- Dandy Mulianda Rahman (NRP: 5016241002)
- RP. Dimas Riswaan R. (NRP: 5016241005)

**Course:** Spatial Programming IUP

## Data sources

| Data | Source |
|---|---|
| Sentinel-2 L2A, tile T49MFM | [Copernicus Browser](https://browser.dataspace.copernicus.eu/). Product: `S2B_MSIL2A_20260914T023529_N0512_R089_T49MFM_20260914T061835` |
| Administrative boundaries (village level, 1:25,000) | [Ina-Geoportal](https://tanahair.indonesia.go.id/portal-web) (dissolved into district and regency boundaries in R) |

The raw Sentinel-2 product (about 1 GB) and the full-resolution rasters are **not** included in this repository because of their size. Download the product above from Copernicus Browser to reproduce the analysis.

## Method

- **Study area:** Mojokerto Regency (Mojokerto City excluded), about 968 km², UTM zone 49S (EPSG:32749).
- **Reflectance:** `(DN - 1000) / 10000`. Bands B05 and B11 are resampled from 20 m to 10 m.
- **Spectral indices:**
  - NDVI = `(B08 - B04) / (B08 + B04)`
  - NDBI = `(B11 - B08) / (B11 + B08)`
  - NDWI = `(B03 - B08) / (B03 + B08)`
  - NDCI = `(B05 - B04) / (B05 + B04)`
- **Classification rules**, applied in this order (later rules override earlier ones):

| Class | Rule |
|---|---|
| Vegetation | Base class |
| Buildings | NDBI > 0.05 and NDVI < 0.45 |
| Clouds | NDWI > -0.15 and NDCI < 0.08 |
| Water | NDWI > 0.05 |

- **Zonal statistics:** Mean, minimum, maximum, median, and standard deviation are calculated for each index in each of the 17 districts.

## Results

| Class | Area (km²) | Share |
|---|---:|---:|
| Vegetation | 654.19 | 67.56% |
| Buildings | 246.46 | 25.45% |
| Water | 3.48 | 0.36% |
| Clouds | 64.22 | 6.63% |

## Repository structure

```text
scripts/   R scripts (analysis and web map)
outputs/   classification map, zonal statistics tables
docs/      interactive web map (served with GitHub Pages)
```

## Step-by-step guide

1. **Install R and the required packages.** Install R, then install the packages used by the project:

   ```r
   install.packages(c(
     "terra", "sf", "dplyr", "leaflet",
     "htmlwidgets", "htmltools", "jsonlite"
   ))
   ```

2. **Download the Sentinel-2 data.** From Copernicus Browser, download the Sentinel-2 L2A product listed in the [Data sources](#data-sources) section. Make sure the selected product corresponds to tile `T49MFM` and the acquisition date of 14 September 2026.

3. **Download the administrative boundary data.** Obtain the village-level administrative boundary shapefile (1:25,000) for the study area from Ina-Geoportal. Keep all shapefile components (for example, `.shp`, `.shx`, `.dbf`, and `.prj`) together in the same folder.

4. **Prepare the project files.** Clone or download this GitHub repository. Extract the Sentinel-2 product and administrative boundary data, then place them in accessible local folders. The large source imagery and full-resolution rasters are not stored in the repository.

5. **Update the file paths.** Open the R scripts in the `scripts/` directory and edit the input and output paths at the beginning of each script so they point to the folders on your computer. The paths in the original scripts may refer to a local Windows directory and will need to be adjusted.

6. **Run the spectral-index and classification analysis.** Open `scripts/analysis_mojokerto_regency.R` in RStudio and run it section by section. This script performs the image preparation, spectral-index calculations, land-cover classification, and district-level zonal statistics.

7. **Generate the interactive web map.** After the analysis outputs have been created, run `scripts/webgis_mojokerto_v4_rstudio.R` to generate the interactive web map.

8. **Review and export the results.** Check the classification map and zonal-statistics tables in the `outputs/` directory. The interactive web-map files are stored in `docs/` for publication through GitHub Pages.

## Limitations

- The Buildings class is mostly bare land: at the end of the dry season, harvested fields have NDBI values similar to settlements.
- Threshold-based cloud (6.63%) is lower than cloud in the Sentinel-2 scene classification band (9.32%); thin clouds are missed.
- Cloud shadow is mostly assigned to Vegetation because only four classes are mapped.
- Thresholds come from the distribution of index values within scene classification classes, not from field data, so accuracy was not tested against reference data.
- Mojoanyar District does not appear separately in the boundary data used (it is likely still merged into Bangsal District).

## Attribution

Contains modified Copernicus Sentinel data (2026). Base maps in the web map: Tiles (c) Esri.
