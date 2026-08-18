# São Paulo Rental Prices | HarvardX PH125.9x Capstone Project

![R](https://img.shields.io/badge/R-276DC3?style=for-the-badge&logo=r&logoColor=white)
![RStudio](https://img.shields.io/badge/RStudio-75AADB?style=for-the-badge&logo=RStudio&logoColor=white)
![Tidyverse](https://img.shields.io/badge/Tidyverse-blue?style=for-the-badge)
![License](https://img.shields.io/badge/license-MIT-green?style=for-the-badge)

An end-to-end Machine Learning and Statistical Modeling project developed as the final "Choose Your Own" (CYO) Capstone requirement for the **HarvardX Data Science Professional Certificate** (PH125.9x).

This repository presents a comprehensive, reproducible data science pipeline that predicts residential rental prices in São Paulo, Brazil. The project evaluates multiple machine learning approaches—ranging from linear baselines to tree-based ensemble methods—focusing on rigorous cross-validation, hyperparameter tuning, and residual post-processing.

See the full report in the `cyo_project.pdf` file.

---
### Prerequisites

* [R](https://www.r-project.org/) (v4.0 or higher)
* [RStudio](https://posit.co/download/rstudio-desktop/) (recommended for executing and knitting the R Markdown report)

### Step-by-Step Execution

1. **Clone the Repository:**
    ```bash
    git clone https://github.com/mauroguzo/PH125.9x_cyo_project.git
    cd PH125.9x_cyo_project
    ```

2. **Run the Main Pipeline Script**

    Execute the standalone R script to download data, run the analysis, and train the models:

    ```bash
    Rscript cyo_project.R
    ```

3. **Generate the PDF Report**:

    To compile the full reproducible PDF report from the R Markdown source file:

    ```R
    rmarkdown::render("cyo_project.Rmd", output_format = "pdf_document")
    ```

---

### 📁 Repository Structure

```text
PH125.9x_cyo_project/
├── dataset.zip             # Dataset obtained from kaggle and GeoSampa
├── cyo_project.R           # Standalone R script
├── cyo_project.Rmd         # R Markdown source file generating the final report
├── cyo_project.pdf         # Compiled PDF report with inline code and visualizations
├── README.md               # Project documentation
└── LICENSE                 # License description
