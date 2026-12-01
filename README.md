# Power Sector Competitiveness Dashboard Simulator Tool

## Overview
The simulator is an interactive component of the overall [Power Sector Competitiveness Dashboard](https://nicholasinstitute.duke.edu/project/power-sector-competitiveness-dashboard).
It allows users to explore policy scenarios and evaluate how changes in regulatory structures, market design, and institutional arrangements affect electricity market competitiveness across Southeastern U.S. states (Alabama, Arkansas, Florida, Georgia, Kentucky, Louisiana, Mississippi, North Carolina, South Carolina, Tennessee, Virginia, and West Virginia).

Built using R Shiny, the [simulator](https://nicholasinstitute.duke.edu/project/power-sector-competitiveness-dashboard/simulator) translates complex policy changes into new values for the Dashboard's underlying indicators, so users can run transparent, reproducible scenario analysis.

## Functionality
1. Scenario Design: Users can modify state policies, regulatory structures, and market arrangements that influence power sector competitiveness. Visualizations update as inputs change.
2. Indicator Adjustment: The simulator maps changes in policy and structural conditions to new values for the indicators used to construct competitiveness scores. These indicators are normalized (0-1) and aggregated using a consistent methodology across states.
3. Score Recalculation: Once inputs are modified, the simulator recomputes:
   * Individual indicator values
   * Composite competitiveness scores
   * Relative state rankings
4. Weights: Users can optionally adjust the relative importance of the three core competitiveness categories:
   * Consumer
   * Structure
   * Regional Market

   By default, each category is equally weighted (one-third each). Changes to the weights update composite competitiveness scores and state rankings in real time.

## Example use cases
The simulator supports research, teaching, and policy evaluation. Example uses include:
* Assessing how expanded consumer options affect competitiveness rankings
* Evaluating the impact of introducing retail competition in a vertically integrated state
* Comparing regional coordination scenarios, such as joining a regional transmission organization or independent system operator (RTO/ISO)

## Files in this repo

`scenario_simulator_PSCD.R`
Code for running and formatting the Shiny app in the Power Sector Competitiveness Dashboard.

`indicator_formatting.R`
Functions for cleaning, transforming, and standardizing indicator values and labels. Generates `indicator_data.rds` and `state_indicator_data.rds`.

`indicator_data.rds`
Processed indicator information used for the Dashboard.

`plot_theming.R`
Global ggplot theme settings for plots used across the Dashboard.
