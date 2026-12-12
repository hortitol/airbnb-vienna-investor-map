# Airbnb Vienna: An Investor's Map

A data-analysis project focused on understanding the Airbnb short-term rental market in Vienna, Austria, and supporting investment and operational decisions through data preprocessing, clustering, statistical analysis, review mining, and geospatial analysis.

## Overview

This project was developed for the *Preprocessing and Advanced Data Analysis Models* course (*Preprocessament i Models Avançats d'Anàlisi de Dades*) at the Universitat Politècnica de Catalunya (UPC). It was completed in two consecutive stages, documented in the D3 and D4 technical reports.

The main objective is to provide an actionable view of the Airbnb market in Vienna from the perspective of an operator or investor: identifying promising areas, understanding which listing and host profiles perform better, exploring seasonal demand patterns, and finding factors associated with listing performance and guest satisfaction.

The repository is divided into two parts:

- **Part 1 - Data Preparation, Clustering and Profiling (D3):** data-quality assessment and exploratory data analysis; outlier detection and treatment; missing-value imputation; feature engineering; mixed-data clustering using K-Prototypes and hierarchical clustering over centroids; availability time-series clustering; and cluster profiling using Class Panel Graphs (CPG), Traffic Light Panels (TLP), and annotated TLPs (aTLP). The results are translated into business-oriented segments and recommendations.
- **Part 2 - Factorial, Textual and Geospatial Analysis (D4):** Multiple Correspondence Analysis (MCA), Factor Analysis of Mixed Data (FAMD), and K-means clustering in factorial space; review-text preprocessing, textual correspondence analysis, and Latent Dirichlet Allocation (LDA); and descriptive and inferential geospatial analysis, including spatial intensity/density patterns and an exploratory analysis of listing prices. This stage extends the first part with textual and spatial perspectives.

> **Language Note:** This README and the repository's standardized file names are in English. The two technical reports are written in **Catalan**. The R and Python source code uses comments, messages, and variable names mainly in **Catalan and Spanish**. The review corpus analysed in Part 2 is in **English**.

## Authors

- [**Meulén Cirillo**](https://github.com/meulencv) (Project Manager)
- [**Jan Vilaregut**](https://github.com/janvilaregut)
- [**Biel Sánchez**](https://github.com/Biel0929)
- [**Uriel Gil Palma**](https://github.com/urielopp)
- **Hugo Ortí**

## Repository Structure

The repository keeps the two project stages separate. Each part contains its technical report, a compressed archive with the corresponding datasets, and the source files used for the analyses.

```text
airbnb-vienna-investor-map/
├── part-1/
│   ├── data.zip                      # Listings and daily neighbourhood availability data
│   ├── report.pdf                    # D3 technical report
│   └── src/
│       ├── exploratory-data-analysis.R
│       ├── multivariate-outlier-detection.R
│       ├── feature-engineering.py
│       ├── traffic-light-functions.R
│       ├── missing-value-imputation.R
│       ├── k-prototypes-clustering.R
│       ├── data-preprocessing.py
│       ├── outlier-cleaning.py
│       ├── cluster-profiling.R
│       ├── traffic-light-profiling.R
│       └── availability-time-series-clustering.R
│
├── part-2/
│   ├── data.zip                      # Structured listing data and review data
│   ├── report.pdf                    # D4 technical report
│   └── src/
│       ├── multiple-correspondence-analysis.R
│       ├── textual-correspondence-analysis.Rmd
│       ├── factor-analysis-of-mixed-data.R
│       ├── geostatistics-type-1.R
│       ├── geostatistics-type-2.R
│       ├── topic-modeling-lda.R
│       └── reviews-preprocessing.py
│
└── README.md
```

### Dataset archive contents

**Part 1 - `part-1/data.zip`**

- `listings.csv`: original Vienna listings dataset.
- `listings-imputed-final.csv`: processed listing dataset after data cleaning and missing-value imputation.
- `neighborhood-availability-daily.csv`: daily availability data used for the neighbourhood time-series analysis.

**Part 2 - `part-2/data.zip`**

- `listings-initial.csv` and `listings-final.csv`: initial and processed structured listing datasets.
- `reviews-initial.csv` and `reviews-final.csv`: initial and processed textual review datasets.

The Part 2 analyses reuse the processed listing data developed in Part 1. The technical reports describe the data preparation and transformations applied at each stage.

## Requirements & Data

### Software & Libraries

The project uses **Python 3.x** and **R**. Exact software and package versions are not pinned in the repository.

**Python 3.x**

Third-party packages imported by the Python scripts:

- `pandas`
- `numpy`
- `gender-guesser` (host-gender feature extraction in Part 1)
- `spacy` (review preprocessing in Part 2)
- `langdetect` (review language detection in Part 2)

Python standard-library modules such as `re`, `math`, and `datetime` are also used and do not require separate installation.

Install the third-party packages with:

```bash
pip install pandas numpy gender-guesser spacy langdetect
python -m spacy download en_core_web_sm
```

The `en_core_web_sm` English-language model is loaded explicitly by the review-preprocessing script and must be available to spaCy.

**R**

The following R packages are loaded or explicitly installed by the project scripts.

Part 1:

```text
DataExplorer, dendextend, NbClust, fpc, cluster, ggpubr, FactoMineR,
modeest, psych, dplyr, purrr, ggplot2, tidyr, shiny, DT, dtw,
tidyverse, dtwclust, visdat, inspectdf, skimr, naniar, corrplot,
dataReporter, SmartEDA, clustMixType, Hmisc, mice, VIM, missForest,
DMwR2, StatMatch, solitude, Rlof, MASS
```

Part 2:

```text
FactoMineR, factoextra, corrplot, ggplot2, ggrepel, dplyr, cluster,
tm, textstem, sp, geoR, sm, gstat, npsp, geohashTools, ggmap,
gridExtra, tidyverse, tmap, car, sf, automap, scales, raster,
spatstat, data.table, leaflet, osmdata, lubridate, topicmodels,
tidytext, tidyr, RColorBrewer, wordcloud, ldatuning
```

`grid` and `stats` are also referenced by the R code; they are part of the standard R distribution. Some scripts install additional packages when run. Spatial packages may require system libraries depending on the operating system. `geostatistics-type-2.R` uses `osmdata` to retrieve OpenStreetMap features and therefore requires an internet connection during that analysis.

**Other technologies**

The project also includes browser-based interactive visualizations using HTML, CSS, and JavaScript. As described in the technical reports, **Leaflet.js** is used for interactive maps and CartoDB map tiles.

### Data

The main structured data source is **Inside Airbnb**, which publishes open datasets for short-term rental listings in different cities: <https://insideairbnb.com/get-the-data/>. This project focuses on Vienna.

**Part 1**

- `listings.csv` contains the original Vienna listings data. The D3 report describes approximately 14,000 listings and 79 variables.
- `listings-imputed-final.csv` contains the processed and imputed listing data. It is used by the clustering and profiling analyses and provides input for several Part 2 analyses.
- `neighborhood-availability-daily.csv` contains daily availability information used in the time-series analysis of Vienna's neighbourhoods/districts.

**Part 2**

- `listings-initial.csv` and `listings-final.csv` contain the initial and processed structured listing data used in the factorial and geospatial analyses.
- `reviews-initial.csv` and `reviews-final.csv` contain the review data used in the textual analysis. The review text is in English.
- The review-preprocessing workflow expects input files named `reviews.csv` and `listings_imputed_final_with_id.csv`. The listing table used in this workflow must include the columns `id`, `host_name`, and `first_name`.
- The MCA, FAMD, and geostatistics scripts use the imputed listing data produced in Part 1. The geospatial analysis reduces the dataset to approximately 7,020 listings after coordinate validation and geographic filtering, as described in the D4 report.

> **Important:** The dataset archives use standardized English file names. Before running the scripts, check that the names and locations of extracted datasets match the input filenames referenced in the relevant R and Python files. The review-preprocessing workflow and the downstream textual analyses also rely on intermediate files generated during preprocessing; their names must remain consistent across the scripts.

## Usage

There is no single entry-point script: the project is a collection of separate R and Python analyses. Extract the relevant `data.zip` archive into a `data/` directory before running the corresponding scripts. Many scripts resolve input and output filenames relative to the current working directory, so run them from the directory containing the datasets or adjust the paths accordingly.

For example, the following commands illustrate the directory convention for Part 1:

```bash
cd part-1
unzip data.zip -d data
cd data
python ../src/data-preprocessing.py
Rscript ../src/availability-time-series-clustering.R
```

These commands are examples of individual script execution, not a complete end-to-end pipeline. The processing stages have dependencies on intermediate files and should be run in the appropriate order.

### Important execution notes

As said, the source files contain filename and path dependencies that should be checked before execution, especially when using the standardized English file names and folder structure shown in this repository.

**Part 1**

- `data-preprocessing.py` reads `listings.csv` and writes `listings_preprocessed.csv`, while `missing-value-imputation.R` expects `listings_preprocessed_out.csv`. These names need to be aligned.
- `multivariate-outlier-detection.R` and `outlier-cleaning.py` refer to `listings_preprocesado.csv`, which differs from the output name used by `data-preprocessing.py` (`listings_preprocessed.csv`).
- `feature-engineering.py` expects an intermediate file named `listings_cleaned_out_neighImp.csv`. Check that the corresponding preprocessing step generates this name, or update the input reference to the appropriate intermediate dataset.
- `missing-value-imputation.R` writes `listings_imputed_final.csv` using `write.csv()` (comma-separated), while downstream scripts such as `k-prototypes-clustering.R` and `exploratory-data-analysis.R` read the file using `sep = ";"`. The read and write delimiters must be consistent.
- `traffic-light-profiling.R` sources the helper script `traffic-light-functions.R`. Keep this filename and the `source()` reference synchronized, and use a project-relative path instead of a machine-specific absolute path.
- `exploratory-data-analysis.R` contains machine-specific Windows output paths for generated reports/codebooks. These should be changed to paths valid on the target machine.

**Part 2**

- `multiple-correspondence-analysis.R`, `factor-analysis-of-mixed-data.R`, `geostatistics-type-1.R`, and `geostatistics-type-2.R` refer to `listings_imputed_final.csv`. The Part 1 archive uses the standardized name `listings-imputed-final.csv`, while the Part 2 archive contains `listings-final.csv`. Align the dataset name or update the corresponding script references before execution.
- The MCA/FAMD scripts use `read.csv(..., sep = ";")`, while the geostatistics scripts use `read.csv2(..., sep = ";")`. Ensure that the CSV delimiter and decimal convention match the reader used by each script.
- `reviews-preprocessing.py` expects `reviews.csv` and `listings_imputed_final_with_id.csv`. Map the corresponding files from the Part 2 and Part 1 datasets to these expected inputs, checking that the listing table contains `id`, `host_name`, and `first_name`.
- `reviews-preprocessing.py` writes `reviews_cleaned_def_5.csv`, which is read by `topic-modeling-lda.R`. However, `textual-correspondence-analysis.Rmd` reads `reviews_cleaned_def.csv` (without `_5`). Align these filenames or provide the appropriate processed review file for each analysis.

Renaming files does not automatically update references in the code. Whenever a source file or dataset is renamed or moved, update the corresponding imports, `source()` calls, input/output filenames, and working-directory-relative paths. The original analysis code and its processing logic should otherwise remain unchanged.

## Online Applications

The project includes the following online tools:

- **Part 1 (D3) decision-support tool:** <https://airbnb-pmaad.vercel.app/>
- **Part 2 (D4) interactive map and dashboard:** <https://www.airbnbvienna.work/>

The Part 2 application presents the project's interactive geographic view of the Airbnb market in Vienna.
