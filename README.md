\# AvianScope



\### Exploring the Relationship Between Traffic, Noise, and Bird Abundance



\## About the Project



AvianScope is an interactive research project that explores how traffic, noise disturbance, temperature, and geography relate to observed bird abundance across the United States.



This project originated from a collaborative research project at the Wharton Data Science Academy. I wanted to build upon our original research by developing an interactive website that makes our findings easier to explore, visualize, and understand.



\## Research Question



How are traffic activity and noise disturbance associated with observed bird abundance, and how do these relationships vary across geographic regions?



\## Research Data



\- 63,815 cleaned bird survey records

\- 49 states

\- 3,906 survey routes included in geographic modeling

\- 26 survey years between 1998 and 2024

\- Bird observations, traffic activity, noise observations, weather, and geographic data



\## Research Methods



The project uses several statistical and machine learning methods:



\- Multiple linear regression

\- Mixed-effects regression

\- Negative binomial regression

\- Random forest regression

\- Geographic data analysis



\## Key Findings



\- Geographic location was an important predictor of observed bird abundance.

\- The negative binomial model estimated approximately 0.4% fewer observed birds per additional noisy survey stop, holding other predictors constant.

\- The geographic random forest achieved an R² of approximately 0.445 on held-out survey routes.

\- Environmental relationships varied across geographic regions and statistical models.



\## Website Features



\- \*\*Geographic Explorer:\*\* Explore Bird Conservation Regions through interactive maps.

\- \*\*Environmental Simulator:\*\* Investigate modeled changes in bird abundance under different environmental conditions.

\- \*\*Geographic Predictor:\*\* Generate predictions for individual survey routes.

\- \*\*Research Analytics:\*\* Explore historical trends and regional differences.

\- \*\*Model Explainability:\*\* Understand which variables contribute to model predictions.

\- \*\*Environmental Responses:\*\* Explore nonlinear relationships between environmental variables and bird abundance.

\- \*\*Route Comparison:\*\* Compare environmental responses across multiple survey routes.

\- \*\*Model Agreement:\*\* Examine similarities and differences between statistical and machine learning predictions.

\- \*\*Research Gallery:\*\* View visualizations from the research analysis.



\## Technologies Used



\- R

\- R Shiny

\- ggplot2

\- Plotly

\- Leaflet

\- Random Forest

\- HTML and CSS

\- Git and GitHub



\## Running the Application



Once the required R packages, datasets, and model files are available, the application can be launched locally using:



```r

shiny::runApp("app")

```



Some large datasets and trained model files are currently stored locally and are not included in this repository.



\## Limitations



Observed bird counts do not represent entire bird populations. Noise observations are not direct measurements of sound levels, and other environmental factors may influence the results.



The relationships identified in this project are statistical associations and do not establish causation.



\## Future Improvements



\- Include additional environmental and habitat variables.

\- Explore species-specific responses to traffic and noise.

\- Investigate urbanization and land-use changes.

\- Improve model performance and geographic predictions.


## Data Source

This project uses publicly available data from the North American Breeding Bird Survey (1966–2024), published by the U.S. Geological Survey.

Dataset: https://doi.org/10.5066/P14SNUV4

I would also like to acknowledge the volunteers who collect bird survey data across North America.

\## Acknowledgments



This project builds upon collaborative research conducted at the Wharton Data Science Academy. I am grateful to my teammates and instructors for their contributions, guidance, and support.



AvianScope extends this research into an interactive platform for environmental exploration and education.

