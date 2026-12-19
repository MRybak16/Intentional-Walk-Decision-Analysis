# Intentional-Walk-Decision-Analysis
Created a model to evaluate the win probability value of intentional walk decisions with any hitter/pitcher/on-deck hitter combination, factoring in the margin of error from on-field variables, then built an app around this model that takes all player, game, and base-out state inputs and outputs the win probability added by walking the hitter. The user can customize the handedness factor and decide how many recent plate appearances (or batters faced) to include in the model. This is then used to compare managers by how well they make these decisions in borderline cases based on each game state and default settings. 

Game-time Decisions Abstract.pdf provides a detailed outline of the project's goal and results as well as the research it builds on. 

.rds files contain all the raw and filtered data used to build and train the model the app is based on. 

iw_decision_model.R is the primary R code file that includes the model's creation, testing, and validation. 

IBB_App.R and app.R both contain different versions of the app that were deployed differently. 

build_hosted_app.R created the app to be hosted by Shiny.

deploy_hosted_app.R deployed the app to Shiny.

app_model.R incorporated the model into the app so it could run independently of the R session. 

IBB App Example (2024 ALCS).png is a partial screenshot of the app under a prominent borderline decision: Stephen Vogt's decision to walk Juan Soto early in game 2 of the 2024 ALCS.

manager_ibb_ranking.csv.xlsx and manager_ibb_rankings-reorganized.csv.xlsx provide different ways to look at manager evaluations across all recorded borderline decisions. (A borderline decision is defined as a situation when the margin of error in the win probability added calculation overlaps with 0).

Here is the link to test it out! https://milesr.shinyapps.io/intentional-walk-decision/

