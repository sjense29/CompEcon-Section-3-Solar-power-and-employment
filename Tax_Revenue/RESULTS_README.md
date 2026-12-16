Solar Installations and County Tax Revenue — Results
 
Overview:
This analysis examines the relationship between solar installations and county-level tax revenue from 2010 to 2023. The original merged dataset includes 5,680 observations across 900 counties.

Main Findings:
- Solar installations have a positive relationship with total county tax revenue and property tax revenue.
- The main fixed-effects models estimate that one additional solar installation is associated with approximately $59,005 in total tax revenue and $53,771 in property tax revenue.
- Both estimates are statistically significant at the 10% level.
- Most logarithmic regression models do not produce statistically significant results.

Robustness Checks:
After removing four counties with unusually large solar markets, the relationship remains positive.

| Revenue Type | Estimated Coefficient | Significance |
|---|---:|---:|
| Total Tax Revenue | $31,714 | p < 0.01 |
| Property Tax Revenue | $29,087 | p < 0.01 |

The smaller coefficients suggest that large solar markets influence the original estimates. However, the relationship becomes more statistically significant after these counties are removed.

Results Files:

| File | Description |
|---|---|
| `01_solar_trends.png` | Solar installation trends over time |
| `02_tax_revenue_trends.png` | County tax revenue trends |
| `03_solar_tax_scatterplot.png` | Relationship between solar installations and tax revenue |
| `04_log_scatterplot.png` | Logarithmic relationship between variables |
| `05_coefficient_comparison.png` | Comparison of regression coefficients |
| `06_main_regressions.png` | Main regression results |
| `07_log_regressions.png` | Logarithmic regression results |
| `08_robustness_regressions.png` | Regression results excluding large solar markets |
| `descriptive_statistics.csv` | Summary statistics |
| `final_solar_tax_dataset.csv` | Merged dataset used in the analysis |
| `regression_results.csv` | Regression estimates |

Limitations:
Although the results suggest a positive relationship, they do not establish causation. Other factors, including local economic growth, tax policies, solar tax incentives, and differences between counties, may influence tax revenue.

Conclusion:
Overall, the results suggest that solar development may contribute to a stronger local tax base. The positive relationship remains after controlling for population, county fixed effects, and year fixed effects. However, the results vary across model specifications, and additional research is needed to establish a causal relationship.
