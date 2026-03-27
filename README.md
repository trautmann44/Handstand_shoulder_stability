# Handstand shoulder stability

## Objective
This project investigates whether shoulder joint stability and mobility are associated with handstand performance quality in novice athletes.

## Data
- Sample: 111 novice college athletes (age 19–23)
- Context: physical education / gymnastics skill assessment
- Outcome variable: handstand execution quality (ordinal E-score)

## Shoulder Function Measures
- Upper Quarter Y Balance Test (YBT-UQ)
- Closed Kinetic Chain Upper Extremity Stability Test (CKCUEST)

## Methods
- Standardized field test data analysis
- Ordinal logistic regression model
- Analysis conducted in R

## Key Result
No statistically meaningful relationship was found between shoulder joint stability/mobility and handstand performance:

- POR ≈ 0.97 (95% CI: 0.91–1.03)
- POR ≈ 1.00 (95% CI: 0.91–1.09)

## Interpretation

The results suggest that shoulder function alone does not explain handstand performance in novice athletes:

- For every 1 cm increase in UQYBT score, the odds of achieving a better handstand (E-score) decreased by approximately 4%.
- For the CKCUEST test, changes in performance had no meaningful effect on handstand quality (POR ≈ 1.00), suggesting no association in this sample.

Possible explanations:
- Shoulder tests measure different movement conditions than handstands
- Participants had insufficient skill level, limiting performance variability
- Other latent factors (e.g., balance control, motor coordination) likely play a larger role

## Tools
R, ordinal regression (porl package), field-based biomechanics testing

## Reference
This analysis is based on a published study:

Title: Are the shoulder joint function, stability, and mobility tests predictive of handstand execution?
Link: https://journals.plos.org/plosone/article?id=10.1371/journal.pone.0302922
DOI: 10.1371/journal.pone.0302922
