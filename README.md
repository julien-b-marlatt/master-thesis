# master-thesis
The importance of species diversity and harvest frequency on the production yield of intensive agricultural grasslands in Iceland

## Research Questions
1. How do species identity and interaction effects differ in their contributions to annual yield over a three year time period?
2. Are species identity and interaction effects altered by the number of cuts within a year?
3. What grassland community design and cutting regime is recommended to maximize annual yield in Iceland over a three year time period?

## Libraries used
* DImodels
* DImodelsVis
* readr
* tidyverse
* statsr
* gridExtra
* MASS
* car
* nlme
* lme4

## Experiment Design
- Location: Iceland
- Species: 2 Grasses (_Phleum pratense_, _Poa pratensis_) and 2 Legumes (_Trifolium pratense_, _Trifolium rapens_)
- 15 communities created using a simplex design
- Communities sown at high and low seed density (blocking factor)
- Two treatments:
    - 30 plots - Low frequency cutting: 2x/year
    - 18 plots - High frequency cutting: 3x/year
- Duration: 3 years
- Biomass yield for each plot's harvest is recorded in tons per hectare (t ha<sup>-1</sup>)

## Data
- Download [Agrodiversity-Study-Biomass_Iceland_a.csv](https://github.com/julien-b-marlatt/master-thesis/blob/main/Data/Agrodiversity-Study-Biomass_Iceland_a.csv)

## Data Processing

### Created new fields:
- Total annual yield (response variable) was calculated by summing the yield per harvest per year for each plot

### Validated/updated data types:
- Covariates for treatment, blocking, and year number of harvest are set as factors

### Created new data frames
- For θ<sub>k</sub> estimation, create and use new data frames for each individual year (k) of harvests

## Statistical Modeling
**Model:** Generalized Diversity-Interaction (GDI) model (Kirwan _et al_., 2009; Connolly _et al_., 2013) with repeated measurements

### Model fitting steps
### Step 1: Fit GDI model fixed effects
1. Select covariance structure (assumed unstructured (UN) structure)
2. GDI models, crossed with treatment and assuming θ<sub>k</sub> = 1 are fit to the data using Maximum Likelihood (ML) estimation
3. Model fit compared using Akaike Information Criterion (AIC) and Likelihood Ratio Test (LRT)

### Step 2: Fit error matrix covariance structure
1. Three covariance structures tested with best fit model from step 1: unstructured (UN), Compound Symmetry (CS), Autoregressive Lag 1 (AR1)
2. Fit covariance structures using Restricted Maximum Likelihood (REML) estimation
3. Model fit compared using AIC

-> _if best fit covariance structure changes, repeat step 1 with new covariance structure_

### Step 3: Test θ<sub>k</sub> = 1
1. Selected model from step 2 is fitted to each year individually with theta as an unknown coefficient
2. Fit the new models using ML estimation
3. Test H<sub>0</sub>: θ<sub>k</sub> = 1 via LRT

-> _if θ<sub>k</sub> != 1, repeat step 2 with estimated θ<sub>k</sub> values_

### Best fit
Full pairwise GDI model with unstructured (UN) covariance error matrix and θ<sub>k</sub> = 1
