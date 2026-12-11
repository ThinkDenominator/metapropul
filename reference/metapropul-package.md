# metapropul: meta-analysis from study data to publication-ready outputs

One function fits the model
([`meta_ratio()`](https://thinkdenominator.github.io/metapropul/reference/meta_ratio.md),
[`meta_prop()`](https://thinkdenominator.github.io/metapropul/reference/meta_prop.md),
[`meta_mean()`](https://thinkdenominator.github.io/metapropul/reference/meta_mean.md),
[`meta_generic()`](https://thinkdenominator.github.io/metapropul/reference/meta_generic.md),
[`meta_cor()`](https://thinkdenominator.github.io/metapropul/reference/meta_cor.md),
[`meta_rate()`](https://thinkdenominator.github.io/metapropul/reference/meta_rate.md));
the same fitted object gives the forest plot, the table, subgroups,
meta-regression, influence and cumulative analyses, publication-bias
diagnostics and risk-of-bias figures.
[`umbrella_review()`](https://thinkdenominator.github.io/metapropul/reference/umbrella_review.md)
organises reported meta-analyses without pooling them, and
[`metapropul_app()`](https://thinkdenominator.github.io/metapropul/reference/metapropul_app.md)
offers the same functions as a point-and-click interface that writes the
R code for you.

## Column names

Every argument that names a column may be given unquoted or as a string:
`meta_prop(dat, tpos, npos, studylab = author)` and
`meta_prop(dat, "tpos", "npos", studylab = "author")` are the same call.

## Options

- `metapropul.quiet`:

  When `TRUE`, informational messages ("Forest plot displayed in
  Viewer", "Table saved to ...") are not printed. Warnings and errors
  are unaffected. Default `FALSE`.

## See also

Useful links:

- <https://github.com/ThinkDenominator/metapropul>

- Report bugs at <https://github.com/ThinkDenominator/metapropul/issues>

## Author

**Maintainer**: Rubeshkumar Polani <rubesh@thinkdenominator.com>
([ORCID](https://orcid.org/0000-0002-0418-7592))

Authors:

- Rubeshkumar Polani <rubesh@thinkdenominator.com>
  ([ORCID](https://orcid.org/0000-0002-0418-7592))

- Yuvaraj Krishnamoorthy <yuvaraj@propulevidence.org>
  ([ORCID](https://orcid.org/0000-0003-4688-510X))

- Salin K Eliyas <salins13@gmail.com>
  ([ORCID](https://orcid.org/0000-0002-8020-5860))

- Manikandanesan Sakthivel <nesanmbbs@gmail.com>
  ([ORCID](https://orcid.org/0000-0002-5438-3970))

- Mogan Kaviprawin <moganka1994@gmail.com>
  ([ORCID](https://orcid.org/0000-0002-1659-059X))
