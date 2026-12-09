# ProfessionalSkills.EIA
Code used to analyze any data presented in my Ecological Impact Assessment.

## Overview
Code and data for the ecological impact assessment of two hillsides (North and South slopes) at Lochranza, Isle of Arran, surveyed over five days in September 2026. This assessment evaluates which slope would benefit more from rewilding. Part of Professional Skills for Ecology and Evolution, University of Edinburgh, 2026.

## Repository contents
-EIAdata : raw survey data sumbitted to a SharePoint that all surveyors had access to
  - Veg Copy.xlsx : vegetation occurrences on the North and South slopes; Phase 1 habitat information
  - COMBINED INSECT DATA COPY.xlsx : sweep netting, brush beating, and moth trap data
  - Excel Bog (1).xlsx : bog and freshwater invertebrate data
  - event_ipt_MamGroup : camera trap and mammal occurrence data
  - bird_bat_data : point count survey and acoustic AudioMoth data
-Figures : output plots used in the EIA
-Scripts : Annotated R code used to create plots seen in EIA

## Tools
- R version [2026.09.0]
- R packages : readxl, dplyr, tidyr, stringr, ggplot2, vegan
- QGIS [4.2], used for Phase 1 Map and Lochranza Habitat Map

## How to replicate
1. Clone/download this repository
2. Open the R project or set the working directory to the repository root
3. Run the scripts in 'R code'. Figures are saved to 'Figures'

## Authors and acknowledgements
Morgan Glenn. Data collected by the 17-person survey team (EEB 26/27 PGT), based at the Lochranza Center.
