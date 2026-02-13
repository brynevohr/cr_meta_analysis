# Cue Reactivity Meta-Analysis

Data processing and analytic code for meta-analysis of fMRI brain activation to cue reactivity in adults with substance use disorders undergoing treatment.

Citation: Evohr B, Wenzel S, Chen N, et al. Cue-Elicited Brain Activity and Treatment Outcomes in Substance Use Disorders: A Meta-Analysis. *JAMA Netw Open.* 2025;8(12):e2548809. [doi:10.1001/jamanetworkopen.2025.48809](https://doi.org/10.1001/jamanetworkopen.2025.48809)

Maintained by Bryn Evohr ([bevohr\@mgh.harvard.edu](mailto:bevohr@mgh.harvard.edu)).

## Set Up

### Prerequisites

Users should first install R and RStudio. R version 4.4.x is expected.

Users will need to obtain access to the project-specific Dropbox folder `Systematic Review`. Request access from Bryn Evohr or Jodi Gilman.

### Configuration

A configuration file will need to be present in the project root, `/config.yml`. The file must specify a file directory which points to the project Dropbox folder. Copy the contents of `config.example.yml` to see how this file should be organized.

## Running Pipeline

This pipeline serves to process raw data extracted from included studies, set up brain analyses in SDM, and build tables and figures. The actual meta-analysis of cue reactivity brain activation is not run here; analyses are run using the SDM-PSI software on Arya and saved to `local_mount/space/arya/1/users/meta_analysis`.

Relevant files are copied to and from Dropbox and Arya using FileZilla or the terminal, and this processing pipeline only reads from files copied to Dropbox. Please access Arya for complete analysis results or to use `FSL` commands or visualizations.

The data processing pipeline runs using the `targets` package. To run the pipeline:

```{r}
targets::tar_make()
```

The outputs of this pipeline include prepared data for analysis and processed results from SDM analyses.
