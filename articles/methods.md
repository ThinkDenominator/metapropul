# Methods and references

metapropul does not implement its own estimators. Every model is fitted
by the established R packages **meta** (Balduzzi, Rücker and Schwarzer
2019) and **metafor** (Viechtbauer 2010), with limit meta-analysis from
**metasens**. metapropul chooses defaults, checks the data, records
every decision and formats the results. This page lists the methods
behind each output and the papers to cite for them.

## Defaults

| Choice | Default | Change with |
|----|----|----|
| Model | Random effects | `model = "fixed"` |
| Between-study variance τ² | REML (Viechtbauer 2005) | `tau_method = "DL"`, `"PM"`, `"ML"`, … |
| Confidence interval for the pooled effect | Knapp–Hartung (Knapp and Hartung 2003) | `ci_method = "classic"` |
| Narrow Knapp–Hartung intervals in homogeneous data | Reported with a warning | `hk_adhoc = "se"`, `"ci"`, `"iqwig6"` (Röver, Knapp and Friede 2015) |
| Prediction interval | Shown (IntHout et al. 2016) | `prediction_interval = FALSE` |
| Proportions | Logit transformation | `sm = "PFT"` (Freeman and Tukey 1950), `pool_method = "glmm"` (Stijnen, Hamza and Özdemir 2010) |
| Zero cells | 0.5 added to studies with a zero cell | `incr`, `method_incr` |

## Methods by output

| Output | Function | Method |
|----|----|----|
| Heterogeneity | every model | Cochran’s Q, I² and τ² (Higgins and Thompson 2002) |
| Subgroups | `subgroup =` in every model | Separate or common τ²; Q test for subgroup differences |
| Meta-regression | [`meta_reg()`](https://thinkdenominator.github.io/metapropul/reference/meta_reg.md) | Mixed-effects meta-regression in metafor; Knapp–Hartung tests with `test = "knha"` |
| Leave-one-out, cumulative | [`forest_influence()`](https://thinkdenominator.github.io/metapropul/reference/forest_influence.md), [`forest_cumulative()`](https://thinkdenominator.github.io/metapropul/reference/forest_cumulative.md) | Re-pooling without each study, or adding one study at a time |
| Contribution to heterogeneity | [`plot_baujat()`](https://thinkdenominator.github.io/metapropul/reference/plot_baujat.md) | Baujat et al. (2002) |
| Small-study effects | [`publication_bias()`](https://thinkdenominator.github.io/metapropul/reference/publication_bias.md) | Egger et al. (1997); Begg and Mazumdar (1994); trim-and-fill (Duval and Tweedie 2000); limit meta-analysis (Rücker et al. 2011) |
| Doi plot and LFK index | [`doi_plot()`](https://thinkdenominator.github.io/metapropul/reference/doi_plot.md) | Furuya-Kanamori, Barendregt and Doi (2018) |
| Risk of bias | [`plot_rob()`](https://thinkdenominator.github.io/metapropul/reference/plot_rob.md), `forest_meta(rob = )` | RoB 2 (Sterne et al. 2019) and other tools listed by [`list_appraisal_tools()`](https://thinkdenominator.github.io/metapropul/reference/list_appraisal_tools.md) |
| Umbrella reviews | [`umbrella_review()`](https://thinkdenominator.github.io/metapropul/reference/umbrella_review.md), [`classify_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/classify_umbrella.md), [`grade_umbrella()`](https://thinkdenominator.github.io/metapropul/reference/grade_umbrella.md), [`assess_review_quality()`](https://thinkdenominator.github.io/metapropul/reference/assess_review_quality.md), [`study_overlap()`](https://thinkdenominator.github.io/metapropul/reference/study_overlap.md) | Credibility classes (Ioannidis 2009; Fusar-Poli and Radua 2018), GRADE (Guyatt et al. 2008), AMSTAR 2 (Shea et al. 2017), ROBIS (Whiting et al. 2016), corrected covered area (Pieper et al. 2014) |

Tests of funnel-plot asymmetry and trim-and-fill describe small-study
effects; metapropul reports them as such and never as proof of
publication bias.

## References

- Balduzzi S, Rücker G, Schwarzer G (2019). How to perform a
  meta-analysis with R: a practical tutorial. *Evidence-Based Mental
  Health* 22:153–160. <doi:10.1136/ebmental-2019-300117>
- Baujat B, Mahé C, Pignon JP, Hill C (2002). A graphical method for
  exploring heterogeneity in meta-analyses. *Statistics in Medicine*
  21:2641–2652. <doi:10.1002/sim.1221>
- Begg CB, Mazumdar M (1994). Operating characteristics of a rank
  correlation test for publication bias. *Biometrics* 50:1088–1101.
  <doi:10.2307/2533446>
- Duval S, Tweedie R (2000). Trim and fill: a simple funnel-plot-based
  method of testing and adjusting for publication bias in meta-analysis.
  *Biometrics* 56:455–463. <doi:10.1111/j.0006-341X.2000.00455.x>
- Egger M, Davey Smith G, Schneider M, Minder C (1997). Bias in
  meta-analysis detected by a simple, graphical test. *BMJ* 315:629–634.
  <doi:10.1136/bmj.315.7109.629>
- Freeman MF, Tukey JW (1950). Transformations related to the angular
  and the square root. *Annals of Mathematical Statistics* 21:607–611.
  <doi:10.1214/aoms/1177729756>
- Furuya-Kanamori L, Barendregt JJ, Doi SAR (2018). A new improved
  graphical and quantitative method for detecting bias in meta-analysis.
  *International Journal of Evidence-Based Healthcare* 16:195–203.
  <doi:10.1097/XEB.0000000000000141>
- Fusar-Poli P, Radua J (2018). Ten simple rules for conducting umbrella
  reviews. *Evidence-Based Mental Health* 21:95–100.
  <doi:10.1136/ebmental-2018-300014>
- Guyatt GH, Oxman AD, Vist GE, et al. (2008). GRADE: an emerging
  consensus on rating quality of evidence and strength of
  recommendations. *BMJ* 336:924–926. <doi:10.1136/bmj.39489.470347.AD>
- Higgins JPT, Thompson SG (2002). Quantifying heterogeneity in a
  meta-analysis. *Statistics in Medicine* 21:1539–1558.
  <doi:10.1002/sim.1186>
- IntHout J, Ioannidis JPA, Rovers MM, Goeman JJ (2016). Plea for
  routinely presenting prediction intervals in meta-analysis. *BMJ Open*
  6:e010247. <doi:10.1136/bmjopen-2015-010247>
- Ioannidis JPA (2009). Integration of evidence from multiple
  meta-analyses: a primer on umbrella reviews, treatment networks and
  multiple treatments meta-analyses. *CMAJ* 181:488–493.
  <doi:10.1503/cmaj.081086>
- Knapp G, Hartung J (2003). Improved tests for a random effects
  meta-regression with a single covariate. *Statistics in Medicine*
  22:2693–2710. <doi:10.1002/sim.1482>
- Pieper D, Antoine SL, Mathes T, Neugebauer EAM, Eikermann M (2014).
  Systematic review finds overlapping reviews were not mentioned in
  every other overview. *Journal of Clinical Epidemiology* 67:368–375.
  <doi:10.1016/j.jclinepi.2013.11.007>
- Röver C, Knapp G, Friede T (2015). Hartung-Knapp-Sidik-Jonkman
  approach and its modification for random-effects meta-analysis with
  few studies. *BMC Medical Research Methodology* 15:99.
  <doi:10.1186/s12874-015-0091-1>
- Rücker G, Schwarzer G, Carpenter JR, Binder H, Schumacher M (2011).
  Treatment-effect estimates adjusted for small-study effects via a
  limit meta-analysis. *Biostatistics* 12:122–142.
  <doi:10.1093/biostatistics/kxq046>
- Shea BJ, Reeves BC, Wells G, et al. (2017). AMSTAR 2: a critical
  appraisal tool for systematic reviews that include randomised or
  non-randomised studies of healthcare interventions, or both. *BMJ*
  358:j4008. <doi:10.1136/bmj.j4008>
- Sterne JAC, Savović J, Page MJ, et al. (2019). RoB 2: a revised tool
  for assessing risk of bias in randomised trials. *BMJ* 366:l4898.
  <doi:10.1136/bmj.l4898>
- Stijnen T, Hamza TH, Özdemir P (2010). Random effects meta-analysis of
  event outcome in the framework of the generalized linear mixed model
  with applications in sparse data. *Statistics in Medicine*
  29:3046–3067. <doi:10.1002/sim.4040>
- Viechtbauer W (2005). Bias and efficiency of meta-analytic variance
  estimators in the random-effects model. *Journal of Educational and
  Behavioral Statistics* 30:261–293. <doi:10.3102/10769986030003261>
- Viechtbauer W (2010). Conducting meta-analyses in R with the metafor
  package. *Journal of Statistical Software* 36(3):1–48.
  <doi:10.18637/jss.v036.i03>
- Whiting P, Savović J, Higgins JPT, et al. (2016). ROBIS: a new tool to
  assess risk of bias in systematic reviews was developed. *Journal of
  Clinical Epidemiology* 69:225–234.
  <doi:10.1016/j.jclinepi.2015.06.005>

## Citing metapropul

`citation("metapropul")` prints the reference to the package. Please
also cite **meta** or **metafor** and the methods you report.
