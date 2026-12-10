.PHONY: render restore submission
PYTHON ?= python3

# Keep PDF creation metadata stable across clean builds of this manuscript.
export SOURCE_DATE_EPOCH ?= 1796688000

# R, Quarto and XeLaTeX need a UTF-8 session on both macOS and Linux.
ifeq ($(shell uname -s),Darwin)
export LC_ALL := en_US.UTF-8
else
export LC_ALL := C.UTF-8
endif

# Quarto's R process uses the same isolated library as the restore step.
export R_PROFILE_USER := $(CURDIR)/renv/activate.R
export RENV_PROJECT := $(CURDIR)
export RENV_PATHS_ROOT := $(CURDIR)/.build/renv
export RENV_PATHS_SANDBOX := $(CURDIR)/.build/sandbox
# A sequential batch build needs no background watchdog or local socket.
export RENV_WATCHDOG_ENABLED := FALSE

render: restore
	quarto render report.qmd --to html
	quarto render report.qmd --to pdf

restore:
	Rscript --vanilla R/restore.R

submission: render
	mkdir -p submission/jesee
	Rscript -e 'source("R/lightlogr_transform.R"); source("R/report_analysis.R"); source("R/report_sun.R"); source("R/report_figures.R"); l <- analyse_light(); write_example_traces(l, "submission/jesee/Figure-1.pdf"); write_exposure_figure(l, "submission/jesee/Figure-2.pdf")'
	$(PYTHON) scripts/submission.py
