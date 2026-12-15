# nwfscSurvey

## Introduction

The **nwfscSurvey** package was written by scientists at the Northwest
Fisheries Science Center (NWFSC) to explore and process survey
composition data for use in groundfish stock assessments. The package
can be used for the NWFSC West Coast Groundfish Bottom Trawl (WCGBTS),
the NWFSC slope survey, the Alaska Fisheries Science Center (AFSC) slope
survey, and the AFSC Triennial survey. The package includes functions
that query the NWFSC data warehouse (currently, unavailable), visualize,
and process the data for use in groundfish assessments.

## Use

**nwfscSurvey** can be used to:

- Pull survey catch, haul, and biological data from the NWFSC data
  warehouse.

- Calculate the design based indices based upon pre-specified
  stratification.

- Create length- and age-composition data expanded by the design-based
  indices formatted for use in Stock Synthesis.

- Create unexpanded conditional age-at-length composition data for use
  in Stock Synthesis.

- Create plots to visualize the data: design-based index plots, bubble
  plots of length and age data, observed sex ratio, and distributions
  across depth and latitude.

## Functions

A list of all functions in the packages can be viewed by:

``` r

ls("package:nwfscSurvey")
```

## Available Surveys

    #>       old_names               
    #>  [1,] "Triennial"             
    #>  [2,] "Triennial"             
    #>  [3,] "AFSC.Slope"            
    #>  [4,] "NWFSC.Slope"           
    #>  [5,] "NWFSC.Combo"           
    #>  [6,] "NWFSC.Shelf"           
    #>  [7,] "NWFSC.Hypoxia"         
    #>  [8,] "NWFSC.Santa.Barb.Basin"
    #>  [9,] "NWFSC.Hook.Line"       
    #> [10,] "NWFSC.Video"           
    #> [11,] "Triennial.Canada"      
    #>       new_names                                                          
    #>  [1,] "AFSC/RACE Triennial Groundfish Shelf Survey"                      
    #>  [2,] "AFSC/RACE Triennial Groundfish Shelf Survey (by NWFSC)"           
    #>  [3,] "AFSC/RACE Slope Survey"                                           
    #>  [4,] "West Coast Groundfish Bottom Trawl Slope Survey"                  
    #>  [5,] "West Coast Groundfish Bottom Trawl Slope/Shelf Combination Survey"
    #>  [6,] "West Coast Groundfish Bottom Trawl Shelf Survey"                  
    #>  [7,] "West Coast Groundfish Bottom Trawl Hypoxia Study"                 
    #>  [8,] "West Coast Groundfish Bottom Trawl Santa Barbara Basin Study"     
    #>  [9,] "Hook and Line"                                                    
    #> [10,] "West Coast Groundfish Bottom Trawl Video Study"                   
    #> [11,] "AFSC/RACE Triennial Groundfish Shelf Survey: Canada"              
    #>       alt_names         
    #>  [1,] "triennial"       
    #>  [2,] "triennial"       
    #>  [3,] "afsc_slope"      
    #>  [4,] "nwfsc_slope"     
    #>  [5,] "wcgbt"           
    #>  [6,] "nwfsc_shelf"     
    #>  [7,] "nwfsc_hypoxia"   
    #>  [8,] "nwfsc_sb_basin"  
    #>  [9,] "nwfsc_hkl"       
    #> [10,] "nwfsc_video"     
    #> [11,] "triennial_canada"

There are a number of trawl survey data sets available. Data from each
survey can be accessed using the original API name (old_name), the new
API name (new_names), or via other lower case strings (alt_names).

## Species Names

Data for specific species can be queried using either a common name
(`common_name`) or a scientific name (`sci_name`). The common name can
be all lower case or the first letter capitalized.

``` r

catch <- pull_catch(common_name = "dover sole")
catch <- pull_catch(common_name = "Dover sole")

bio <- pull_bio(common_name = "Pacific ocean perch")
bio <- pull_bio(common_name = "pacific ocean perch")
```

## Examples

### NWFSC WCGBT Survey

#### Pull data

Pull both the catch and biological data for the NWFSC WCGBTS:

``` r

catch <- pull_catch(common_name = "sablefish")

bio <- pull_bio(common_name = "sablefish")
```

the default survey input for each of the `pull_` functions is to return
data from the NWFSC West Coast Groundfish Bottom Trawl Survey (WCGBTS)
and does not need to be specified if the goal is the query WCGBTS data.

#### Define strata

Depth and latitude strata are required to calculate a design-based index
of abundance as well as length and age compositions. The strata should
be specific to the range where the species in question has been
observed. Note that the WCGBTS sampling design has changes in sampling
intensity at 183 and 549 meters and north and south of 34.5 degrees
latitude, so these should generally be included as strata breaks if the
range spans these values.

``` r

strata <- create_strata(
  names = paste(
    sep = "_",
    rep(times = 4, c("55m-183m", "183m-549m", "549m-900m", "900m-1280m")),
    rep(each = 4, c("32-34.5", "34.5-42.0", "42.0-46.0", "46.0-49"))
  ),
  depths_shallow = rep(times = 4, x = c(55, 183, 549, 900)),
  depths_deep = rep(times = 4, x = c(183, 549, 900, 1280)),
  lats_south = rep(each = 4, x = c(32, 34.5, 42, 46.0)),
  lats_north = rep(each = 4, x = c(34.5, 42.0, 46.0, 49))
)
```

#### Index of abundance

Calculate the design based index of abundance:

``` r

biomass <- get_design_based(
  data = catch,
  strata = strata
)
```

[`get_design_based()`](../reference/get_design_based.md) returns a list
with elements `$biomass_by_strata` and `$biomass`, where the second
element is the design based index of abundance aggregated across strata.
If the `dir` function input is specified, the function writes a csv file
inside the dir input location to a “forSS3” folder.

Plot the coastwide design based index of abundance with uncertainty
intervals:

``` r

plot_index(
  data = biomass,
  plot = 1
)
```

#### Length composition data

[`get_expanded_comps()`](../reference/get_expanded_comps.md) calculates
and formats the length-composition data for Stock Synthesis:

``` r

length_comps <- get_expanded_comps(
  bio_data = bio,
  catch_data = catch,
  comp_bins = seq(10, 40, 2),
  strata = strata,
  comp_column_name = "length_cm",
  output = "full_expansion_ss3_format",
  two_sex_comps = TRUE,
  input_n_method = "stewart_hamel"
)
```

The above call will calculate the length frequencies for use in Stock
Synthesis. This function returns a list of sexed and unsexed length
composition data formatted for Stock Synthesis. If the `dir` function
input is specified, it will write these dataframes to separate csv files
inside the dir input location to a “forSS3” folder. In the above example
the input sample size is calculated based on the Stewart and Hamel
approach (e.g., unique samples calculated as a function of species type
and tows).

To plot the length frequency data:

``` r

p <- plot_comps(
  data = length_comps
)
```

If the `dir` function input is specified, then a png of the plot will be
saved to the `dir` location.

There is also a function to create raw or unexpanded composition data
that works for either length or age data.

``` r

raw_length_comps <- get_raw_comps(
  data = bio,
  comp_bins = seq(10, 40, 2),
  comp_column_name = "length_cm",
  two_sex_comps = TRUE
)
```

This function returns a list of sexed and unsexed length composition
data formatted for Stock Synthesis. The input sample size is set equal
to the number of samples in the data frame.

#### Marginal age composition data

``` r

age_comps <- get_expanded_comps(
  bio_data = bio,
  catch_data = catch,
  comp_bins = 1:40,
  strata = strata,
  comp_column_name = "age_years",
  output = "full_expansion_ss3_format",
  two_sex_comps = TRUE,
  input_n_method = "stewart_hamel"
)
```

The above call will calculate the marginal age-composition data for the
age data in a format for Stock Synthesis. This function returns a list
of sexed and unsexed age composition data formatted for Stock Synthesis.
If the `dir` function input is specified, it will write these dataframes
to separate csv files as well. In the above example the input sample
size is calculated based on the Stewart and Hamel approach (e.g., unique
samples calculated as a function of species type and tows).

To plot the age frequency data:

``` r

p <- plot_comps(
  data = age_comps
)
```

If the `dir` function input is specified, then a “plot” folder will be
created in the directory location and a png of the plot will be saved.

There is also a function to create raw or unexpanded composition data
that works for either length or age data.

``` r

raw_age_comps <- get_raw_comps(
  data = bio,
  comp_bins = 1:40,
  comp_column_name = "age_years",
  two_sex_comps = TRUE
)
```

This function returns a list of sexed and unsexed marginal age
composition data formatted for Stock Synthesis. The input sample size is
set equal to the number of samples in the data frame.

#### Conditional-age-at-length data

To calculate conditional-age-at-length data formatted for Stock
Synthesis:

``` r

caal <- get_raw_caal(
  data = bio,
  len_bins = seq(10, 40, 2),
  age_bins = 1:40
)
```

Creates unexpanded conditional-age-at-length data for each sex with
input sample sizes based on the observed number of fish in each length
bin by year. It returns a data frame with conditional-age-at-length data
by sex (sex = 0, sex = 1, sex = 2). If the `dir` function input is
specified, it will write the data frame to a csv file.

#### Maps

To make a map showing the distribution of density in aggregate and by
year:

``` r

p <- plot_cpue_map(
  data = catch
)
```

#### Additional data visualization

There are a number of additional plotting functions that users should
explore to understand their data:
[`plot_bio_patterns()`](../reference/plot_bio_patterns.md),
[`plot_cpue()`](../reference/plot_cpue.md),
[`plot_length_age()`](../reference/plot_length_age.md),
[`plot_sex_ratio()`](../reference/plot_sex_ratio.md),
[`plot_sex_ratio_strata()`](../reference/plot_sex_ratio_strata.md),
[`plot_var_length_at_age()`](../reference/plot_var_length_at_age.md)and
[`plot_weight_length()`](../reference/plot_weight_length.md).
