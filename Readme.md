The app lets you build and evaluate policy bundles across nine key issue areas, see how popular they are with the British public overall and with specific demographic subgroups, and compare two different 
bundles side by side. It draws on a survey of more than 8,000 respondents who each rated five randomly generated policy platforms, producing over 40,000 individual ratings. 
Regression models trained on these data power all predictions in the app. 
Before running the app, you need to generate the model data by running the preparation script: ratings_make_app_data_feb.R

This script requires two input files: • conjoint_ratings.csv — the conjoint profile data • conjoint_data_raw_scores.csv — the raw respondent rating scores
It will produce app_data.rda and levs.rda, which the app loads at runtime. Once the data files are in place, launch the app from R: 
The app uses survey-weighted regression models (estimated with svyglm) that were fit to the conjoint data. For each subgroup option, a separate interaction model was estimated.
When you select a policy bundle and a subgroup, the app uses the relevant model's coefficients to compute a predicted rating — the estimated average support score that bundle would receive among that group. 
All ratings are on a 0–100 scale (the original 0–10 survey scale, rescaled by multiplying by 10). How to Use the App Tab 1: Policy Bundles This is the main feature of the app. Using the dropdown menus in the sidebar, select one policy position for each of the nine issue areas Comparing Two Bundles Click Show Bundle Comparisons to reveal a second set of dropdown menus alongside the first. You can then build a second policy bundle and compare the two side by side. This is useful for isolating the effect of changing a single policy — for example, keeping all nine areas the same except defence — or for contrasting two entirely different platforms. Once you have made your selections, the app displays a bar chart and summary table showing the predicted public support for that bundle on a 0–100 scale, based on how real survey respondents reacted to similar bundles. Interpreting the green highlight: Policy bundles with a predicted support score of 56 or above (the 75th percentile) are highlighted with a green border, indicating particularly widespread public support.

Filtering by Subgroup The Sub-groups dropdown lets you break down support by demographic characteristics.

Tab 2: Individual Policies This tab focuses on a single policy domain rather than a full bundle. Use the Choose a Policy Domain dropdown to select
an issue area and explore how each individual policy option within that domain is rated. • Policies in the 75th percentile of support (score ≥ 56) are marked with a dot. •
Use the Group Display By toggle to view results either grouped by policy option or by subgroup, making it straightforward to compare how different segments of the population rate the same policy.
