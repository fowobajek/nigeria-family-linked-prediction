# Family-linked prediction of child stunting in Nigeria

This repository accompanies the family-linkage analysis of the 2008, 2013, 2018 and 2024 Nigeria Demographic and Health Surveys. The primary analysis compares three sets of predictors for stunting among the same children with verified household and current-partner links. The secondary analysis compares joint and separate prediction of four outcomes among children with a household link. Its population includes families without a partner interview.

## Figures from aggregate results

Extract the supplementary aggregate CSV files into one directory. From this repository, run:

    Rscript plot_family_figures.R /absolute/path/to/aggregate_results /absolute/path/to/figures

This command draws the four manuscript figures using the aggregate tables and base R graphics. It does not require the survey microdata.

## Licensed inputs and software

Registered researchers can request access to the four Nigeria DHS rounds through the [DHS Program](https://dhsprogram.com/data/available-datasets.cfm). Place the unzipped SPSS recode files beneath one private data directory. The input_files.csv manifest identifies the filenames and variables used from the seven recodes for each round. Each listed filename must occur exactly once under the data directory. KR supplies child records, BR identifies the latest live birth, IR supplies women's records, HR and PR supply household and roster records, CR records the interviewed couple, and MR verifies the male respondent identifier. The recorded current partner does not establish biological paternity.

The original analysis used R 4.6.1 with data.table 1.18.6.1, haven 2.5.5, tidyselect 1.2.1, gbm 2.3.1, ggplot2 4.0.4 and knitr 1.52. The neural networks are implemented in base R. The full package list is recorded in the supplementary session information. Keep the input data and analysis working directory in private storage because local computation writes fitted models and child-level prediction caches there.

## Prepare the analytic populations

Run the following commands from the root of this code directory, substituting your local paths. The preparation option reads the licensed inputs and constructs the linked cohorts and labels without fitting a model.

    DHS_DATA_DIR=/absolute/path/to/dhs_files Rscript run.R --prepare-only

The expected primary counts are 64,289 eligible children with valid stunting status, 30,759 with verified links and positive partner weights, and 6,747 in the 2024 linked test cohort.

## Reproduce the analyses

    DHS_DATA_DIR=/absolute/path/to/dhs_files FAMILY_WORK_DIR=/absolute/path/to/private_work ML_PROFILE=full ML_CORES=3 Rscript run.R

The standard command runs the primary analysis and no-current-illness sensitivity, followed by the four-outcome neural comparison. Append --stunting to run the two boosted-tree analyses, or --multitask to run only the neural comparison. The full profile uses 1,000 paired evaluation draws, 200 training refits per boosted-tree contrast, and five seeds per final neural model. The integration profile uses a shortened grid and fewer replicates for software checks.

The run prints a private output path ending in output/full/family. Use that directory as the first argument of the figure command when plotting newly computed aggregate results. Input contents, code and profile determine the working path. Keep the same software, inputs and code for resumption of interrupted bootstrap computations. Tables are written as full-precision CSV exports and formatted HTML and LaTeX versions.

## Analysis files and design details

The entry point run.R reads the manifest and joins the survey files through survey.R. The settings.R module defines study constants, survey-weight normalisation and output helpers. The models.R, checkpoint.R and reporting.R modules implement train-only encoding, gradient boosting, model evaluation and resampling. The analysis.R module contains the paired stunting comparisons and removal of current child illness variables. The multitask.R module defines the four labels, feature groups, neural network, validation procedure and comparisons.

The primary comparison uses men's survey weights from the couples file for children with verified links. The multi-outcome comparison uses the maternal interview weight carried by child records, divides maternal-task training weights by the number of eligible child rows for each mother, and averages maternal predictions across siblings for evaluation. Primary evaluation intervals condition on fitted predictions. Training-refit intervals hold the selected hyperparameters fixed. For the historical 2008 resampling, the implementation uses the zone-by-residence fallback for an uninformative supplied stratum field; the documented survey design was state by residence. The primary fixed-prediction contrasts use 2024 strata.
