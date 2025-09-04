# ZamCovid_CEPI_extended_dominance

Public repository to the manuscript

> Optimising the adoption of CEPI’s 100-day mission in low-income settings of 
the Southern Africa region: an extended dominance modelling study in Kabwe, Zambia

This is an [`orderly`](https://github.com/vimc/orderly) project. The directories are:

* `src`: create new reports here
* `global`: R scripts with some basic functions used across reports
* `draft`: versioned results of running your report
* `archive`: committed reports from draft

## Running the analysis

A sequence of tasks needs to be run to infer (fit) the model parameters to reproduce all results and plots in the manuscript. This is sketched out as a workflow in the [`run.R`](run.R) script, it is also described here for documentation purposes.

For the publication manuscript, the fitting tasks were run over several days on an HPC server. However, shorter MCMC (deterministic) and pMCMC (stochastic) chains can be run on a local computer as follows:

1. Run the `ZamCovid_kabwe_data` task to prepare the data for fitting.
2. Run the `ZamCovid_kabwe_parameters` task.
3. Run the `ZamCovid_kabwe_fits` task for each of the central or sensitivity analysis scenarios.
4. Run the `ZamCovid_kabwe_sens_analysis` task.
5. Run the `ZamCovid_kabwe_simulation` task.
6. Run the `ZamCovid_kabwe_sim_pars` task for each of the central or sensitivity analysis scenarios.
7. Run the `ZamCovid_kabwe_simulation` task for each of the same scenarios as the simulation parameters task above.
8. Run the `ZamCovid_kabwe_cea` task for the central scenario, varying healthcare demand assumptions.
9. Run the `ZamCovid_kabwe_ext_dom` task for the central scenario and the same healthcare demand assumptions as the CEA task above.

Note the `ZamCovid_kabwe_sens_analysis` task will require a matching set of parameters (2) and fitting (3) tasks with all of central and other assumptions used for sensitivity analysis, as specified in `run.R`. Also note that tasks 2 to 4 can be run either with the deterministic equivalent or the full stochastic model. The `ZamCovid_kabwe_simulation` task, however, depends on the `ZamCovid_kabwe_fits` task with the stochastic model and central parameters.

## Requirements

The core requirement is our [ZamCovid](https://mrc-ide.github.io/ZamCovid/) package and its dependencies. Please ensure you install the versions we used for preparation of the manuscript:

```r
remotes::install_github(c(
  "mrc-ide/dust@v0.15.1",
  "mrc-ide/mcstate@v0.9.21",
  "mrc-ide/ZamCovid@v0.2.0"))
```

You will also need [orderly v.1.4.3](https://www.vaccineimpact.org/orderly/) which can be installed with

```r
drat:::add("vimc")
install.packages("orderly")
```

## License

MIT © Imperial College of Science, Technology and Medicine
