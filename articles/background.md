# Background and related projects

## Sources

Much of the package code was based on two previous interactive
meta-analyses apps:

- Röseler, L., Körner, R., & Schütz, A. (2021). Dynamic Meta-Analysis.
  Retrieved from <https://osf.io/ns65r/>, Shiny app accessible
  [here](https://metaanalyses.shinyapps.io/bodypositions/)
- Röseler, L., Weber, L., Helgerth, K. A. C., Stich, E., Günther, M.,
  Tegethoff, P., Wagner, F. S., Ambrus, E., Antunovic, M., Barrera, F.,
  Halali, E., Ioannidis, K., McKay, R., Milstein, N., Molden, D. C.,
  Papenmeier, F., Rinn, R., Schreiter, M. L., Zimdahl, M., Allen, E.,
  Bahník, S., Baumeister, R. F., Bermeitinger, C., Bickenbach, S. L. C.,
  Blank, P. A., Blower, F. B. N., Bögler, H. L., Boo, F. L.,
  Boruchowicz, C., Bühler, R. L., Burgmer, P., Cheek, N. N., Dohle, S.,
  Dorsch, L., Dück, M. S., Fels, S.-A., Fischer, A. L., Frech, M.-L.,
  Freira, L., Friedinger, K., Genschow, O., Harris, A., Hartig, B.,
  Häusser, J. A., Hedgebeth, M., Henkel, M., Horvath, D., Hügel, J. C.,
  Igna, E. L. E., Imhoff, R., Intelmann, P., Karg, A. H., Klamar, A.,
  Klein, C., Klusmann, B., Knappe, E., Köppel, L.-M., Koßmann, L.,
  Kraft, P., Kroworsch, M. K., Krueger, S. M., Kühling, S., Lagator, S.,
  Lammers, J., Loschelder, D. D., Navajas, J., Norem, J. K., Novak, J.,
  Onuki, Y., Page, E., Panse, F., Pavlovic, Z., Pearton, J., Rebholz, T.
  R., Rodgers, S., Röseler, J. J., Rostekova, A., Roßmaier, K. V.,
  Sartorio, M., Scheelje, L., Schindler, S., Schreiner, N. B., Seida,
  C., Shanks, D. R., Siems, M.-C., Stitz, M., Starkulla, M., Stäglich,
  M., Thies, K., Thum, E., Undorf, M., Unger, B. D., Urlichich, D.,
  Vadillo, M. A., Wackershauser-Sablotny, V., Wessel, I., Wolf, H.,
  Zhou, A., & Schütz, A. (2022). OpAQ: Open Anchoring Quest, Version
  1.1.48.95. <https://dx.doi.org/10.17605/OSF.IO/YGNVB>, Shiny app
  accessible [here](https://metaanalyses.shinyapps.io/OpAQ/)

The introductory sample is the CC-BY-4.0 mental-health pool from
Dannheim et al. (2025),
[doi:10.5271/sjweh.4219](https://doi.org/10.5271/sjweh.4219). Its 12
signed Hedges-g effects, CI-derived SEs, membership and changes are
attributed in `inst/examples/dannheim`. Existing Aksayli/Coles data
retain their verified source licences and attribution in
`inst/COPYRIGHTS`.

[Licence
audit](https://github.com/LukasWallrich/metaUI/blob/main/validation/licensing-audit.md)
records the sources and licences of bundled code and data.

## Related projects

- Allbritton et al.’s [A General Tool for Living
  Meta-Analysis](https://dallbrit.shinyapps.io/Meta_regression_app/)
  ([source](https://github.com/davidallbritton/living-meta-analysis-app),
  [doi:10.5281/zenodo.21938551](https://doi.org/10.5281/zenodo.21938551))
  is the closest related tool. Analysts upload their data or use curated
  files, select studies by criteria generated from the data’s columns,
  and fit frequentist and Bayesian models; release 1.5.1 adds multilevel
  models and meta-regression. The app downloads R code that reproduces
  the displayed analyses, and a copy with a saved selection file reopens
  with, for example, an article’s selections. Its model menu and
  interface are those of the shared app, whereas metaUI generates a
  separate app whose models and explanations each author edits. The tool
  is described in:

Allbritton, D., Gómez, P., Angele, B., Vasilev, M., & Perea, M. (2024).
Breathing Life Into Meta-Analytic Methods. *Journal of Cognition*, 7(1),
61. [doi:10.5334/joc.389](https://doi.org/10.5334/joc.389)

Other related tools include [Metapsy](https://www.metapsy.org/)
(analysis workflow inspiration), the [Cooperation
Databank](https://cooperationdatabank.org/) (dataset exploration),
[PsychOpen CAMA](https://cama.psychopen.eu/) (cumulative meta-analysis),
and the [taVNS HRV app](https://vinzentwolf.shinyapps.io/taVNSHRVmeta/)
(a Bayesian living meta-analysis). These are references, not
endorsements or sources of bundled code.

Compared with these projects, metaUI’s intended contribution is an
author-owned app with editable R source.
