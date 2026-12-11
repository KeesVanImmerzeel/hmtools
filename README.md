# hmtools

**hmtools** is an R package for converting vector data (points, lines, polygons) and associated attributes into a multi-layer raster object suitable for:

- Environmental analysis
- Hydrogeological analysis
- Landscape classification
- Machine learning
- Clustering
- Supervised classification (Random Forest)
- Spatial statistics

The package stores all raster layers, metadata, lookup tables and statistics in a single object of class `hm`.

---

# Features

## Create hm objects

Create an `hm` object from:

- a vector layer (shape)
- a reference raster
- one or more existing raster files (`hm_create_from_raster`)

For every attribute:

- Numeric attributes are rasterized directly.
- Character and factor attributes are converted to integer identifiers and rasterized.
- Lookup tables are automatically generated.

Additional helper layers are created:

- `X`
- `Y`
- `CellID`

Example from vector:

```r
hm <- hm_create(
    shp    = "SoilMap.shp",
    raster = "ReferenceRaster.tif"
)
```

Example from raster file(s):

```r
hm <- hm_create_from_raster(
    files = c("AHN.tif", "Slope.tif")
)
```

---

## Validation

Validate the internal consistency of an hm object.

```r
report <- hm_validate(hm)

print(report)
```


Individual checks:


```r
hm_check_grid_alignment(hm)

hm_check_categorical(hm)

hm_check_completeness(
    hm,
    layers    = c("AHN", "Slope"),
    threshold = 0.5
)
```

---

## Simple storage

Store complete analysis datasets in a single file.

```r
hm_write(
    hm,
    "ProjectArea.rds"
)

hm <- hm_read(
    "ProjectArea.rds"
)
```

The package automatically handles wrapping and unwrapping of raster layers for efficient storage.

---

## Inspection

Explore the contents of an `hm` object.

```r
hm

summary(hm)

hm_get_variables(hm)

hm_get_metadata(hm)

hm_get_statistics(hm)
```

Example output:

```text
Layer             Type
-----------------------------------
AHN               numeric
Slope             numeric
Bodem_ID          categorical
Landgebruik_ID    categorical
X                 helper
Y                 helper
CellID            helper
```

---

## Convert to machine-learning tables

Convert all raster layers to a tabular format.

```r
df <- hm_to_dataframe(
    hm,
    decode_ids = TRUE
)

head(df)
```

Result:

| CellID | X | Y | AHN | Slope | Bodem | Landgebruik |
|---------|---------|---------|---------|---------|---------|---------|
| ... | ... | ... | ... | ... | ... | ... |

Each row represents a raster cell.

Each column represents a raster layer.

---

## Raster access

Access all layers or selected layers.

```r
r <- hm_as_raster(hm)

ahn <- hm_get_layer(
    hm,
    "AHN"
)

sel <- hm_get_layers(
    hm,
    c(
        "AHN",
        "Slope"
    )
)
```

---

## Clustering

The package includes support for k-means clustering.

Typical workflow:

```r
library(hmtools)

# Create hm object
hm <- hm_create(
    shp    = "Environment.shp",
    raster = "ReferenceRaster.tif"
)

# Inspect variables
hm_get_variables(hm)

# Convert to dataframe
df <- hm_to_dataframe(
    hm,
    decode_ids = TRUE
)

# Run clustering
result <- hm_cluster(
    hm,
    layers = c(
        "AHN",
        "Slope",
        "Landgebruik_ID"
    ),
    k = 8
)

terra::plot(result$raster)

# Run Random Forest prediction
rf_result <- hm_rf_predict(
    hm,
    target     = "Habitattype_ID",
    predictors = c("AHN", "Slope", "Bodem_ID"),
    num_trees  = 500
)

terra::plot(rf_result$raster)
hm_rf_plot_importance(rf_result)

# Save object
hm_write(
    hm,
    "Environment.rds"
)
```


Use hm_cluster_safe() to automatically verify data completeness before clustering:


```r
result <- hm_cluster_safe(
    hm,
    layers    = c("AHN", "Slope", "Bodem_ID"),
    k         = 8,
    threshold = 0.5
)
```


Determine a suitable number of clusters:

```r
elbow <- hm_elbow(
    hm,
    vars  = vars,
    k_max = 20
)

plot(
    elbow$k,
    elbow$WSS,
    type = "b"
)
```

Run the clustering:

```r
km <- hm_kmeans(
    hm,
    vars = vars,
    k    = 8
)
```

Summarize cluster characteristics:

```r
summary_tbl <- hm_cluster_summary(
    hm,
    km
)

print(summary_tbl)
```

Create a cluster raster:

```r
r_cluster <- hm_kmeans_raster(
    hm,
    km
)

terra::plot(r_cluster)
```

---

## Random Forest prediction

Supervised classification of a categorical target layer using the
ranger package.

```r
result <- hm_rf_predict(
    hm,
    target     = "Habitattype_ID",
    predictors = c(
        "Bodem_ID",
        "Landgebruik_ID",
        "AHN",
        "Slope"
    ),
    num_trees  = 500
)

print(result)
terra::plot(result$raster)
hm_rf_plot_importance(result)
```

# Building blocks

Train a model:

```r
rf <- hm_rf(
    hm,
    target     = "Habitattype_ID",
    predictors = c("AHN", "Slope", "Bodem_ID"),
    num_trees  = 500,
    importance = "impurity"
)
```

Apply the model to produce a prediction raster:

```r
r_pred <- hm_rf_raster(
    hm,
    rf
)
```

Extract and plot variable importance:

```r
imp <- hm_rf_importance(rf)

hm_rf_plot_importance(rf)
```

Assess prediction accuracy:

```r
acc <- hm_predict_accuracy(
    observed  = df$Habitattype_ID,
    predicted = terra::values(r_pred)
)

acc$accuracy
acc$confusion
```

---

## Plotting

Plot all raster layers:

```r
plot(hm)
```

Plot a single layer:

```r
plot(
    hm,
    "AHN"
)
```

Plot selected layers:

```r
plot(
    hm,
    c(
        "AHN",
        "Slope"
    )
)
```

Plot clustering results:

```r
hm_plot_cluster(
    hm,
    km
)
```

---

# The hm object

An `hm` object contains:

```r
hm
|
+-- rasters
+-- layer_info
+-- lookups
+-- statistics
+-- attributes
+-- metadata
```

---

## rasters

Raster layers stored as a `PackedSpatRaster`.

Typical layer types:

- numeric variables
- categorical variables
- helper layers (`X`, `Y`, `CellID`)

---

## layer_info

Information about all layers.

Example:

| Layer | Type | SourceField |
|---------|---------|---------|
| AHN | numeric | AHN |
| Bodem_ID | categorical | Bodem |
| X | helper | generated |

---

## lookups

Lookup tables for categorical variables.

Example:

| Code | Text |
|---------|---------|
| 1 | Sand |
| 2 | Clay |
| 3 | Peat |

---

## statistics

Descriptive statistics for all raster layers.

Example:

| Layer | N | Min | Max | Mean | SD |
|---------|---------|---------|---------|---------|---------|
| AHN | ... | ... | ... | ... | ... |

---

## attributes

Original vector attribute table.

---

## metadata

Project metadata:

- CRS
- extent
- resolution
- number of rows
- number of columns
- number of cells
- number of layers
- creation timestamp

---

# Typical workflow

```r
library(hmtools)

# Create hm object
hm <- hm_create(
    shp    = "Environment.shp",
    raster = "ReferenceRaster.tif"
)

# Inspect variables
hm_get_variables(hm)

# Convert to dataframe
df <- hm_to_dataframe(
    hm,
    decode_ids = TRUE
)

# Run clustering
km <- hm_kmeans(
    hm,
    vars = c(
        "AHN",
        "Slope",
        "Landgebruik_ID"
    ),
    k = 8
)

# Create cluster map
r_cluster <- hm_kmeans_raster(
    hm,
    km
)

terra::plot(r_cluster)

# Save object
hm_write(
    hm,
    "Environment.rds"
)
```

---

# Dependencies

Core dependencies:

- terra
- dplyr
- tidyr
- stats

Suggested packages:

- ggplot2
- testthat
- knitr
- rmarkdown

---

# Future functionality

Planned extensions include:

- PCA
- Hierarchical clustering
- Self-organizing maps (SOM)
- XGBoost
- Correlation analysis
- Variable importance analysis
- Spatial prediction workflows
- Environmental zonation tools

---

# Author

Kees van Immerzeel


2026
