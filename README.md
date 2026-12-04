# OULAD Student Engagement Dashboard

## Project Overview

This project investigates associations between virtual learning environment (VLE) engagement and academic outcomes using the Open University Learning Analytics Dataset (OULAD). It combines quantitative statistical analysis with an interactive R Shiny dashboard to present engagement patterns, academic outcomes and adjusted statistical associations.

The project was developed as part of the MSc IT Project Management programme at the University of the West of Scotland.

## Dataset

The analysis uses the publicly available Open University Learning Analytics Dataset, containing historical educational records from 2013–2014.

- Student-module presentation records: 32,593
- Unique students: 28,785
- Academic modules: 7
- Module presentations: 22
- Original VLE activity records: 10,655,280

Dataset source: https://doi.org/10.24432/C5KK69

## Software Requirements

- R 4.6.1
- RStudio
- data.table 1.18.4
- ggplot2 4.0.3
- nnet 7.3-20
- shiny 1.15.0

## Project Structure

- `data/` – Original OULAD datasets, obtained separately.
- `output/` – Generated statistical results, prepared data and analytical charts.
- `OULAD_Salman.R` – Data preprocessing, statistical analysis and automated testing.
- `app.R` – Standalone interactive R Shiny dashboard.
- `data_dictionary.csv` – Analytical variable definitions.
- `data_source.txt` – Dataset attribution and source information.
- `README.md` – Project documentation and execution instructions.

## Installation and Execution

1. Install R and RStudio.
2. Download the original OULAD dataset.
3. Extract the seven CSV files into the data folder.
4. Open RStudio and set the working directory to the project folder.
5. Install the required packages using:

`install.packages(c("data.table", "ggplot2", "nnet", "shiny", "testthat"))`

6. Execute the main analytical script:

`source("OULAD_Salman.R")`

The script performs preprocessing, descriptive analysis, regression modelling, sensitivity analysis, automated testing and dashboard execution. Generated results are stored in the output folder.

## Standalone Dashboard

After completing the statistical analysis, open `app.R` in RStudio and select Run App. The dashboard loads the prepared analytical outputs without repeating statistical modelling.

Alternatively, execute the following command in the RStudio Console:

`shiny::runApp(".")`

## Dashboard Features

- Academic outcome distributions
- VLE engagement comparisons
- Assessment submission comparisons
- Weekly engagement trends
- Module and presentation filtering
- Multinomial regression results
- Model diagnostics
- Data quality summaries
- CSV summary export

## Statistical Analysis

The analysis includes descriptive statistics, Kruskal–Wallis tests, multinomial logistic regression, presentation interaction analysis and sensitivity analyses.

Pass serves as the reference academic outcome. Adjusted regression models account for studied credits, previous attempts, educational background and module presentation.

## Testing and Validation

All twelve automated verification checks passed. These checks examined dataset availability, composite key uniqueness, record preservation, valid academic outcomes, engagement indicators, assessment scores, outcome percentages, regression convergence, click aggregation and dashboard filtering.

Manual dashboard testing verified module and presentation filtering, engagement indicator selection and full-sample CSV export functionality.

## Research Limitations

The study uses historical observational data from one distance-learning institution. Recorded clicks and active days represent behavioural activity rather than direct measurements of comprehension, motivation or learning quality.

Repeated VLE keys, unequal participation windows, missing assessment scores, repeated student observations and unmeasured confounding restrict statistical inference.

The dashboard represents a functional analytical prototype rather than a validated educational intervention. The findings do not establish causal relationships or educational effectiveness.

## Data Governance

The original dataset is publicly available under the Creative Commons Attribution 4.0 International licence (CC BY 4.0). The dashboard presents aggregated analytical findings without displaying individual student identifiers.

Original and prepared student-level datasets should be obtained or regenerated locally rather than redistributed through the public project repository.

## Dataset Reference

Kuzilek, J., Hlosta, M. and Zdrahal, Z. (2017) 'Open University Learning Analytics dataset', Scientific Data, 4, article 170171.

Article DOI: https://doi.org/10.1038/sdata.2017.171

Dataset DOI: https://doi.org/10.24432/C5KK69

Dataset repository: https://archive.ics.uci.edu/dataset/349/open+university+learning+analytics+dataset