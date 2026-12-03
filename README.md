# BMoPPLSRE
## Simulation Study

The `simulation_study/` folder contains R scripts for reproducing the simulation studies presented in the manuscript, including data generation, model estimation, marginalized likelihood calculation, latent dimension selection, and model comparison. Six simulation scenarios are considered, varying the true number of latent classes (two, three, and four) and the difficulty of class identification (easy and hard), with 100 simulation replicates per scenario.

### 1. `data_generation/`

This folder contains six R scripts for generating simulated datasets under different numbers of latent classes and levels of class separation. Each scenario uses 800 individuals and 68-dimensional predictors, with loading parameters and predictor noise obtained from the real-data application.

- `2class_easy.R`: Generates data with two well-separated latent classes.
- `2class_hard.R`: Generates data with two weakly separated latent classes and imbalanced class proportions.
- `3class_easy.R`: Generates data with three well-separated latent classes.
- `3class_hard.R`: Generates data with three weakly separated latent classes and imbalanced class proportions.
- `4class_easy.R`: Generates data with four well-separated latent classes.
- `4class_hard.R`: Generates data with four weakly separated latent classes and imbalanced class proportions.

### 2. `model_code/`

This folder contains six R scripts for fitting candidate models with one to five latent classes under the six simulation scenarios defined in `data_generation/`. 

- `2class_easy_5models.R`: Fits five candidate models under the two-class easy scenario.
- `2class_hard_5models.R`: Fits five candidate models under the two-class hard scenario.
- `3class_easy_5models.R`: Fits five candidate models under the three-class easy scenario.
- `3class_hard_5models.R`: Fits five candidate models under the three-class hard scenario.
- `4class_easy_5models.R`: Fits five candidate models under the four-class easy scenario.
- `4class_hard_5models.R`: Fits five candidate models under the four-class hard scenario.

For each simulated dataset and candidate model, 6000 MCMC iterations are performed, with the first 4000 burned. The resulting posterior samples are saved for subsequent likelihood calculation and latent dimension selection. 

### 3. `marginalized likelihood/`

This folder contains R scripts for calculating individual-level marginalized log-likelihoods for candidate models with one to five latent classes under the six simulation scenarios defined in `data_generation/`. The likelihoods are obtained by integrating out the latent factors and summing over latent class memberships, and are subsequently used for WAIC and LOOIC calculation and model comparison.

**Simulation scenario folders:**

- `2class_easy/`: Two-class easy scenario.
- `2class_hard/`: Two-class hard scenario.
- `3class_easy/`: Three-class easy scenario.
- `3class_hard/`: Three-class hard scenario.
- `4class_easy/`: Four-class easy scenario.
- `4class_hard/`: Four-class hard scenario.

**R scripts within each scenario folder:**

- `likelihood_1.R`: Calculates the marginalized log-likelihood for the single-class model.
- `likelihood_2.R`: Calculates the marginalized log-likelihood for the two-class mixture model.
- `likelihood_3.R`: Calculates the marginalized log-likelihood for the three-class mixture model.
- `likelihood_4.R`: Calculates the marginalized log-likelihood for the four-class mixture model.
- `likelihood_5.R`: Calculates the marginalized log-likelihood for the five-class mixture model.

Each script calculates individual-level log-likelihoods using 2000 posterior draws for each of the 100 simulated datasets.

### 4. `variable_selection/`

This folder contains seven R scripts for evaluating global and class-specific latent dimension selection under the six simulation scenarios. The scripts extract and sort the posterior means of global and class-specific shrinkage parameters from the corresponding correctly specified models across 100 simulation replicates.

- `shrink_para_2class_easy.R`: Extracts shrinkage parameters for the two-class easy scenario.
- `shrink_para_2class_hard.R`: Extracts shrinkage parameters for the two-class hard scenario.
- `shrink_para_3class_easy.R`: Extracts shrinkage parameters for the three-class easy scenario.
- `shrink_para_3class_hard.R`: Extracts shrinkage parameters for the three-class hard scenario.
- `shrink_para_4class_easy.R`: Extracts shrinkage parameters for the four-class easy scenario.
- `shrink_para_4class_hard.R`: Extracts shrinkage parameters for the four-class hard scenario.
- `Visualization.R`: Calculates summary statistics and visualizes global and class-specific shrinkage parameters across simulation replicates, using the four-class easy scenario as an illustrative example. The same procedure can be applied to the remaining five scenarios with minor modifications.

### 5. `WAIC&Model_SelectionR.R`

This script calculates WAIC and LOOIC and their standard errors, for candidate models with one to five latent classes under all six simulation scenarios using the marginalized log-likelihoods. It summarizes model comparison results across 100 simulation replicates, evaluates model selection accuracy, and performs paired Wilcoxon signed-rank tests to compare the correctly specified model against underfitted and overfitted models.
