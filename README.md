<!-- README.md is generated from README.Rmd. Please edit that file -->

# Paper Helicopter: SPC and DOE Project

INE3013 Quality Management

Doğa Güler, Sena Sağdıç, Zeynep Ceren İlgün, Mustafa Ulaş Pakır

## About the project

We treated a paper helicopter as a small manufacturing process. Each helicopter is cut and folded from an A4 paper strip, dropped from 2.5 m and timed until it touches the floor. Flight time is the quality characteristic, and longer is better. The team set a lower specification limit of LSL = 1.50 s.

The project follows one improvement cycle in three phases:

1. Phase 1 (baseline SPC). Twenty helicopters of the standard design (8 cm rotor, 9 cm body, one paper clip) were dropped three times each. X̄ and R charts checked whether the process was in control, and Cpk measured its capability.
2. Phase 2 (DOE). A 2³ full factorial experiment tested rotor length (6 or 10 cm), body length (6 or 10 cm) and the number of paper clips (1 or 2). The runs were flown in random order, and the Phase 1 noise estimate decided which effects were real.
3. Phase 3 (confirmation and control). Twelve helicopters were built at the best setting. New control limits, a staged chart and a before and after comparison showed how much the process improved, and a control plan was written for the new design.

Before Phase 1 we also checked the timing error by having two people time the same ten flights.

## Repository contents

```
paper-helicopter-ine3013/
├── README.Rmd                      source of this page
├── README.md
├── paper-helicopter-ine3013.Rproj  RStudio project file
├── code/
│   └── Appendix_B_R_Code.R         analysis for report Sections 3 to 6
└── data/
    └── Tum_Gecerli_Ucus_Verileri.csv   all valid flight times
```

## Data

The data file has one row per drop. Column names are in Turkish:

| Column | Meaning |
|---|---|
| Aşama | Phase (Pre-test, Phase 1, Phase 2, Phase 3) |
| Helikopter ID | Helicopter label (PT-, P1-, D-, P3-) |
| Uçuş no | Drop number |
| Kanat (cm) | Rotor length |
| Gövde (cm) | Body length |
| Ataş | Number of paper clips |
| Süre (s) | Flight time |
| Ölçümcü 1 (s), Ölçümcü 2 (s) | Readings of the two timers in the pre-test |
| Not | Note |

A quick look at the drops in each phase:

```r
flights <- read.csv("data/Tum_Gecerli_Ucus_Verileri.csv",
                    check.names = FALSE, fileEncoding = "UTF-8")
drops <- subset(flights, !is.na(`Süre (s)`))
tab <- do.call(rbind, lapply(split(drops$`Süre (s)`, drops$Aşama), function(x)
  data.frame(Drops = length(x), Mean = round(mean(x), 3), Min = min(x), Max = max(x))))
knitr::kable(tab)
```

|        | Drops|  Mean|  Min|  Max|
|:-------|-----:|-----:|----:|----:|
|Phase 1 |    60| 1.761| 1.48| 2.11|
|Phase 2 |    24| 1.722| 1.24| 2.31|
|Phase 3 |    36| 2.068| 1.84| 2.39|

Phase 2 rows are stored in the randomized flight order. For P1-14 and P1-15 the file holds the corrected readings, and the original readings are listed in Appendix A of the report.

## Reproducing the analysis

Open `paper-helicopter-ine3013.Rproj` in RStudio, then open `code/Appendix_B_R_Code.R` and click Source (Ctrl+Shift+S). The script uses base R only, so no packages need to be installed. The data are written into the script, which means each section (3, 4, 5 and 6) can also be run on its own.

The script prints the tables and draws the report figures:

| Report section | Output |
|---|---|
| 3 Measurement system check | Paired t-test, Figure 3 |
| 4 Phase 1 | Control limits, run rules, Cpk, s(X̄), Figures 4 and 5 |
| 5 Phase 2 | Effects, significance test, prediction, Figures 6 to 8 |
| 6 Phase 3 | New limits, prediction check, before and after table, Figures 9 to 11 |

## Main results

| Measure | Phase 1 | Phase 3 |
|---|---|---|
| Mean flight time | 1.761 s | 2.068 s |
| Average range R̄ | 0.229 s | 0.124 s |
| Cpk (LSL = 1.50 s) | 0.64 | 2.58 |
| Ppk (LSL = 1.50 s) | 0.51 | 1.44 |
| Drops below LSL | 2 of 60 | 0 of 36 |
| In control | Yes | No (4 X̄ points outside) |

Rotor length was the only significant factor in the experiment, adding about 0.45 s. The chosen setting was a 10 cm rotor, a 10 cm body and one clip. In Phase 3 the mean flight time rose by 0.31 s and capability passed the 1.33 target. The X̄ chart still showed four helicopters outside the limits, because the drop-to-drop variation became small enough to reveal differences between individual helicopters. The control plan adds a dimensional check to the build to deal with this.

## References

Box, G. E. P. (1992). Teaching engineers experimental design with a paper helicopter. *Quality Engineering, 4*(3), 453–459.

Montgomery, D. C., Jennings, C. L., & Pfund, M. E. (2010). *Managing, controlling, and improving quality*. Wiley.
