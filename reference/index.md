# Package index

## Fit a model

One function per data type. Every model returns the same kind of object,
so every output function below works on all of them.

- [`meta_ratio()`](https://thinkdenominator.github.io/metapropul/reference/meta_ratio.md)
  : Meta-analysis of ratio measures
- [`meta_prop()`](https://thinkdenominator.github.io/metapropul/reference/meta_prop.md)
  : Meta-analysis of proportions
- [`meta_mean()`](https://thinkdenominator.github.io/metapropul/reference/meta_mean.md)
  : Meta-analysis of means (MD or SMD)
- [`meta_generic()`](https://thinkdenominator.github.io/metapropul/reference/meta_generic.md)
  : Generic inverse-variance meta-analysis
- [`meta_cor()`](https://thinkdenominator.github.io/metapropul/reference/meta_cor.md)
  : Meta-analysis of correlations
- [`meta_rate()`](https://thinkdenominator.github.io/metapropul/reference/meta_rate.md)
  : Meta-analysis of incidence rates

## Report it

Forest plots and tables, customisable by meaning rather than by
position.

- [`forest_meta()`](https://thinkdenominator.github.io/metapropul/reference/forest_meta.md)
  : Forest plot for meta-analysis results
- [`forest_labels()`](https://thinkdenominator.github.io/metapropul/reference/forest_labels.md)
  : Default forest-plot labels of a fitted model
- [`table_meta()`](https://thinkdenominator.github.io/metapropul/reference/table_meta.md)
  : Summary table for meta-analysis results
- [`table_subgroups()`](https://thinkdenominator.github.io/metapropul/reference/table_subgroups.md)
  : Tabulate subgroup meta-analysis results

## Explain the heterogeneity

Subgroups are a model option; moderators are a meta-regression.

- [`meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/meta_reg.md)
  : Meta-regression
- [`predict_meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/predict_meta_reg.md)
  : Predict from a meta-regression model
- [`diagnose_meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/diagnose_meta_reg.md)
  : Diagnose a meta-regression model
- [`table_meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/table_meta_reg.md)
  : Tabulate meta-regression results
- [`plot_meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/plot_meta_reg.md)
  : Plot meta-regression results and diagnostics
- [`bubble_plot()`](https://thinkdenominator.github.io/metapropul/reference/bubble_plot.md)
  : Bubble plot for meta-regression

## Check robustness

Leave-one-out, cumulative and Baujat views of the same model.

- [`forest_influence()`](https://thinkdenominator.github.io/metapropul/reference/forest_influence.md)
  : Influence forest plot
- [`table_influence()`](https://thinkdenominator.github.io/metapropul/reference/table_influence.md)
  : Leave-one-out influence table
- [`forest_cumulative()`](https://thinkdenominator.github.io/metapropul/reference/forest_cumulative.md)
  : Cumulative forest plot
- [`table_cumulative_meta()`](https://thinkdenominator.github.io/metapropul/reference/table_cumulative_meta.md)
  : Cumulative meta-analysis table
- [`plot_heterogeneity()`](https://thinkdenominator.github.io/metapropul/reference/plot_heterogeneity.md)
  : Leave-one-out heterogeneity plot
- [`plot_baujat()`](https://thinkdenominator.github.io/metapropul/reference/plot_baujat.md)
  : Baujat plot

## Assess small-study effects

Asymmetry tests, trim-and-fill, limit meta-analysis, funnel and DOI
plots — reported as what they test, never as “bias present”.

- [`publication_bias()`](https://thinkdenominator.github.io/metapropul/reference/publication_bias.md)
  : Publication bias assessment
- [`table_publication_bias()`](https://thinkdenominator.github.io/metapropul/reference/table_publication_bias.md)
  : Tabulate publication-bias diagnostics
- [`doi_plot()`](https://thinkdenominator.github.io/metapropul/reference/doi_plot.md)
  : DOI plot and LFK index for funnel asymmetry

## Risk of bias and critical appraisal

RoB 2, ROBINS-I, QUADAS-2, NOS, AMSTAR 2, ROBIS and custom tools;
traffic-light, summary and forest + risk-of-bias figures.

- [`list_appraisal_tools()`](https://thinkdenominator.github.io/metapropul/reference/list_appraisal_tools.md)
  : List supported risk-of-bias and critical-appraisal tools
- [`appraisal_template()`](https://thinkdenominator.github.io/metapropul/reference/appraisal_template.md)
  : Create an appraisal data template
- [`validate_rob()`](https://thinkdenominator.github.io/metapropul/reference/validate_rob.md)
  : Validate risk-of-bias data
- [`validate_appraisal()`](https://thinkdenominator.github.io/metapropul/reference/validate_appraisal.md)
  : Validate critical-appraisal data
- [`summarise_appraisal()`](https://thinkdenominator.github.io/metapropul/reference/summarise_appraisal.md)
  : Summarise critical-appraisal judgements
- [`plot_rob()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md)
  : Traffic-light plot for risk of bias or study appraisal
- [`plot_rob_summary()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob_summary.md)
  : Summary plot for risk of bias or study appraisal
- [`plot_appraisal()`](https://thinkdenominator.github.io/metapropul/reference/plot_appraisal.md)
  : Plot critical-appraisal judgements
- [`plot_appraisal_summary()`](https://thinkdenominator.github.io/metapropul/reference/plot_appraisal_summary.md)
  : Plot a critical-appraisal summary

## Umbrella reviews

Keep each review’s result as published; classify credibility, record
GRADE, assess review quality, overlap and primary-study diagnostics.

- [`umbrella_review()`](https://thinkdenominator.github.io/metapropul/reference/umbrella_review.md)
  : Construct an umbrella-review evidence object
- [`classify_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/classify_umbrella.md)
  : Classify statistical credibility in an umbrella review
- [`grade_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/grade_umbrella.md)
  : Record structured GRADE judgements
- [`assess_review_quality()`](https://thinkdenominator.github.io/metapropul/reference/assess_review_quality.md)
  : Store AMSTAR 2 or ROBIS review-quality assessments
- [`diagnose_umbrella_primary()`](https://thinkdenominator.github.io/metapropul/reference/diagnose_umbrella_primary.md)
  : Diagnose primary-study evidence within each source meta-analysis
- [`study_overlap()`](https://thinkdenominator.github.io/metapropul/reference/study_overlap.md)
  : Quantify primary-study overlap across reviews
- [`sensitivity_umbrella_overlap()`](https://thinkdenominator.github.io/metapropul/reference/sensitivity_umbrella_overlap.md)
  : Compare prespecified review-selection strategies
- [`table_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/table_umbrella.md)
  : Create a review-by-review umbrella table
- [`plot_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/plot_umbrella.md)
  : Plot reported meta-analysis results in an umbrella review
- [`plot_study_overlap()`](https://thinkdenominator.github.io/metapropul/reference/plot_study_overlap.md)
  : Plot citation matrices, pairwise overlap, or CCA

## The app

The same functions behind a point-and-click interface that writes the R
code for you.

- [`metapropul_app()`](https://thinkdenominator.github.io/metapropul/reference/metapropul_app.md)
  : Launch the metapropul graphical interface

## Example data

Bundled datasets used in the articles and examples.

- [`dat_bcg`](https://thinkdenominator.github.io/metapropul/reference/dat_bcg.md)
  : Example Dataset: dat_bcg
- [`dat_normand1999`](https://thinkdenominator.github.io/metapropul/reference/dat_normand1999.md)
  : Normand 1999 Meta-analysis Dataset (Continuous Outcomes)
- [`Fleiss1993bin`](https://thinkdenominator.github.io/metapropul/reference/Fleiss1993bin.md)
  : Fleiss1993bin: Aspirin After Myocardial Infarction Dataset (Binary
  Outcomes)
- [`Olkin95`](https://thinkdenominator.github.io/metapropul/reference/Olkin95.md)
  : Example dataset: Olkin95
- [`caffeine`](https://thinkdenominator.github.io/metapropul/reference/caffeine.md)
  : Caffeine and Endurance Performance Dataset
- [`cisapride`](https://thinkdenominator.github.io/metapropul/reference/cisapride.md)
  : Cisapride and Reflux Esophagitis Dataset
- [`lungcancer`](https://thinkdenominator.github.io/metapropul/reference/lungcancer.md)
  : Lung Cancer and Smoking Cohort Study Dataset
- [`amlodipine`](https://thinkdenominator.github.io/metapropul/reference/amlodipine.md)
  : Amlodipine Clinical Trial Dataset
- [`Pagliaro1992`](https://thinkdenominator.github.io/metapropul/reference/Pagliaro1992.md)
  : Portal Vein Thrombosis After Splenectomy Dataset
- [`umbrella_reviews`](https://thinkdenominator.github.io/metapropul/reference/umbrella_reviews.md)
  : Example umbrella-review data: reported meta-analysis results
- [`umbrella_overlap`](https://thinkdenominator.github.io/metapropul/reference/umbrella_overlap.md)
  : Example umbrella-review data: review-study membership
- [`umbrella_primary`](https://thinkdenominator.github.io/metapropul/reference/umbrella_primary.md)
  : Example umbrella-review data: primary-study estimates
