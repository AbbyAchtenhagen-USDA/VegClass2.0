# VegClass2.0
This package provides a suite of functions that are used to derive vegetation classifications from Forest Vegetation Simulator output. 

## Overview
VegClass2.0 is an R package for converting Forest Vegetation Simulator (FVS) output into stand-level vegetation classification and summary attributes. It reads FVS database output, processes each stand or case, and calculates a standard set of vegetation metrics such as basal area, trees per acre, quadratic mean diameter, canopy cover, and size/density measures.

The package supports multiple regional rule sets, including Regions 1 (now contains Old Growth classification), 2, 3, and 8, as well as MPSG (Mountain Planning Service Group) classifications. It can also add optional outputs such as HSS, compute variables, potential fire metrics, fuels, carbon, and volume measures when the required database tables are available.

VegClass2.0 is designed to run on single databases or in parallel across many stands, producing a combined CSV output that can be used for reporting, analysis, or downstream processing. Custom variables and custom output scripts can also be included to support project-specific workflows.


## Featured updates

- Parallel processing in `main()` to speed up stand processing.
- Automatic input-database indexing to improve runtime.
- User control over the number of processing cores.
- `Stand_CN` included in the output `.csv`.
- Option to remove database indices after processing.
- Support for custom classification scripts.
- Option to remove selected attributes from the final `.csv`.
- Duplicate custom attribute names are automatically renamed with a `_2` suffix so processing can continue.
- R1 Old Growth Classification
- Export graphs and plots 

## Getting started
### Install directly from code.fs
Create a personal access token on [code.fs.usda.gov](https://code.fs.usda.gov/settings/tokens) with permission to read this repository.

Run the following lines of code to install vegClass2.0
```r
if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes")
}
your_token <- "paste_your_token_here"
remotes::install_github(
  "forest-service/VegClass", 
  auth_token=your_token, 
  host="code.fs.usda.gov/api/v3"
  )

library(vegClass2.0)
```

### Install from ZIP (local install)
From this repository page, select Code → Download ZIP, then run the following in R (replace the example path with your downloaded ZIP file path):
```r
if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes")
}
remotes::install_local(
  "C:/Users/your_username/Downloads/VegClass-main.zip",
  upgrade = "never"
)
```

This repository includes two primary ways to run vegClass:

- `run_vegClass.R` runs the main processing workflow directly.
-  running `runVegClassApp()` or the `app.R` provides a draft Shiny interface that runs the same workflow and auto-fills inputs from `run_vegClass.R`.


The app allows inputs to be edited before execution, supports viewing output `.csv` files directly in the interface, and shows flowcharts explaining classification logic when you click output values. You can also load an output `.csv` that was not produced by the app in order to inspect flowcharts or generate plots.

## Included supporting files

- `R/custom_project_attr_template.r` is a starting template for building a custom function that vegClass can run. It can be found in the `R` folder
- `attribute_logic_dictionary_detailed.md` describes how each output attribute is generated.
- `CustomVars_vegClass.xlsx` is the original vegClass custom-variable "order form" and can be referenced through `customVars` if you want to use the provided custom variables.
- `ADD_NEW_REGION.md` describes how to permanently add in a new region or project classification.

## Notes

- The app is still a work in progress.
- Plots can take a while to render when many variables are selected.

## Support

Questions can be sent to Abby at `abby.acthenhagen@usda.gov`.
