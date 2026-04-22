# 🎬 Cinematic Success Analysis: What makes a box-office hit?

## 📌 Project Overview
This project explores the fundamental question of the film industry: **What determines whether a movie becomes a commercial blockbuster or a critical darling?** Using a comprehensive dataset of movies, this analysis goes beyond simple exploratory data analysis (EDA). It incorporates statistical hypothesis testing, Return on Investment (ROI) calculations, and predictive modeling (Logistic Regression) to identify the key drivers of cinematic success.

## 🎯 Business Objectives
* Identify the most profitable movie genres based on median Return on Investment (ROI).
* Analyze the correlation between production budget, gross revenue, and audience ratings.
* Determine if movie length significantly impacts viewer satisfaction.
* Build a predictive model to classify movies as "Hits" based on multiple financial and critical factors.

## 🛠️ Tech Stack & Libraries
* **Language:** R
* **Data Manipulation:** `dplyr`, `tidyverse`, `stringr`
* **Data Visualization:** `ggplot2`, `ggcorrplot`, `scales`
* **Statistical Analysis:** `DescTools`, Base R Stats (Wilcoxon test, GLM)

## 📊 Key Insights & Findings

1. **Budget vs. Quality:** Correlation mapping reveals a strong positive relationship (0.72) between budget and revenue, confirming that high investments generally drive commercial success. However, there is a near-zero correlation (-0.01) between budget and audience ratings. *Conclusion: Money builds reach, but it doesn't buy critical acclaim.*
2. **The "Epic" Effect:** A Wilcoxon rank-sum test confirmed the hypothesis that feature-length "epic" movies (>150 minutes) receive statistically significant higher ratings than standard-length films.
3. **Genre Evolution:** Since the 1990s, the volume of cinematic production has skyrocketed. While Drama and Comedy remain historical staples, Action movies have emerged as a dominant pillar of the modern industry.
4. **Predicting a "Hit":** A Logistic Regression model was built to predict "Hit" status (defined as having above-median ROI and a rating > 7.0). The model indicates that while budget correlates with revenue, the ultimate status of a "Hit" is most strongly driven by artistic quality (vote average) and community engagement (vote count), rather than the runtime or budget alone.

## 📂 Project Structure
* `movies.csv` - The raw dataset containing financial, categorical, and critical data about the movies (ensure minimum 100 votes for relevance).
* `analiza_filmow.R` - The main R script containing data cleaning, visualizations, statistical tests, and the predictive model.

## 💡 How to Run
1. Clone this repository.
2. Ensure you have the required R packages installed (`install.packages(c("tidyverse", "DescTools", "ggcorrplot", "scales"))`).
3. Run the script in RStudio to reproduce the visualizations and statistical models.
