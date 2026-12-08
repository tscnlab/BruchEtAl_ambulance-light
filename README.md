# Melanopic light exposure during rotating shifts in ambulance personnel

Franziska Bruch, Johannes Zauner and Manuel Spitschan studied eight ambulance personnel during a seven-day rotation in Munich, Germany. This repository contains the de-identified measurements and the executable Brief Communication.

[Read the PDF](report.pdf) · [Download the interactive HTML](https://github.com/tscnlab/BruchEtAl_ambulance-light/raw/refs/heads/main/report.html) · [Open the Quarto notebook](report.qmd)

## Reproduce the report

Run the following command from a clean checkout.

```sh
make render
```

The build restores the R packages pinned in `renv.lock` and generates the self-contained HTML, line-numbered PDF, three 600-dpi figures and [duty coverage audit](results/duty-coverage.csv). The reference environment is R 4.5.0, Quarto 1.6.43, Make, XeLaTeX (TeX Live 2022), and Arial for both R graphics and PDF text. The first build may need internet access to install the locked R packages and their system dependencies. Open the downloaded HTML in a browser to use the offline trace explorer.

## Source data

| File | Contents |
| --- | --- |
| [Minute measurements](data/measurements.csv.gz) | The observed wrist melanopic equivalent daylight illuminance (lx) and movement (PIM counts per minute) for every recorded minute in the analysis windows. Local clock minutes run from 0 (midnight) to 1439. A recorded zero is a measurement. A missing row indicates an unrecorded minute within an otherwise observed interval. |
| [Duty roster](data/roster.csv) | One row per worker and roster day. Duty clock times are local. A night shift ends the next day. The disputed-start field flags two early shifts for the timing sensitivity analysis. |
| [Recording windows](data/recording-windows.csv) | Start-inclusive, end-exclusive minute offsets from midnight on roster day 1. The source intervals give the device coverage needed to distinguish a study cutoff from a missing duty reading. The linkage flag identifies records with inconsistent source labels for a sensitivity analysis. |
| [Shift diaries](data/shift_diary.csv) | One row per observed worker–shift-type combination (21 rows). The five counts give more, less or equal sunlight relative to days off and yes/no sleep on duty. Rows are ordered independently within each shift type. |
| [End-of-study responses](data/wear_experience.csv) | One unlinked row per worker (eight rows), with responses on discomfort, changes in sleep and changes in general behaviour. A missing item had no explicit response in the source summary. |

Worker codes were assigned for public release. The minute readings retain the measured values and their order within each worker’s seven-day record. Dates are represented by roster days 1–7 and local clock minutes. The analysis uses a common fictitious calendar origin for time arithmetic. The questionnaire records have no key linking them to the wrist data. The protocol and cohort are described in Franziska Bruch’s 2025 Technical University of Munich thesis, cited in the report.

## Figures and analyses

- [Figure 1](figures/example-traces.png) shows an individual week of wrist activity and melanopic EDI, the duty roster and recording coverage. The HTML explorer includes all eight workers. The example worker’s roster includes an early shift, two late shifts, three nights and a return to late duty. The solar markers use an illustrative Munich week (2–8 October 2025, 48.149°N, 11.570°E) for every worker. Roster day 1 uses the first day of this reference week, and so on. Individual recording dates are withheld. The solar calculation uses the US Naval Observatory’s geometric horizon definition. [Solar coordinates](https://aa.usno.navy.mil/faq/sun_approx) · [Rise and set](https://aa.usno.navy.mil/faq/RST_defs)
- [Figure 2](figures/shift-exposure.png) shows worker means, cumulative minute distributions and exposure in 30-minute bins from the start of duty. The primary analysis includes 42 duties with 480 light readings each. Each worker contributes equally within each shift type. The exact Skillings–Mack test compares the available shift labels within workers (62,208 permutations). Pairwise sign tests use Holm adjustment. Sensitivities admit partial duties or omit records with uncertain source linkage or duty times.
- [Figure 3](figures/rest-timing.png) shows the longest period of sustained rest and total rest over the 16 hours following duty. The R implementation adapts the Munich Actimetry Sleep Detection Algorithm to 10-minute activity bins. Sensitivities vary the low-movement threshold from 10% to 25% of the local activity mean. [Algorithm paper](https://doi.org/10.1111/jsr.13371)
- Table 1 gives the questionnaire responses, rostered duties represented by diaries, and duties with complete light or rest scoring. The first notebook cell constructs the full analysis objects, including sensitivity analyses and test results.

## Licenses

The study data in `data/` and derived data in `results/` are licensed under [Creative Commons Attribution 4.0 International](LICENSES/CC-BY-4.0.txt). Attribute the dataset to Franziska Bruch, Johannes Zauner and Manuel Spitschan, cite the study and indicate changes. The authors’ analysis and visualization code, including the executable notebook, trace viewer and Makefile, is licensed under the [GNU General Public License, version 3 only](LICENSES/GPL-3.0-only.txt). The renv bootstrap and Vancouver citation style retain their respective licenses.
