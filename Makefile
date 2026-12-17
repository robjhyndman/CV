# Use TeX Live's pdflatex rather than texres (texres can't use the Fira fonts)
TEXLIVE_BIN ?= /usr/local/texlive/2026/bin/x86_64-linux
export PATH := $(TEXLIVE_BIN):$(PATH)

# The project's R, set up by rig. It skips ~/.Renviron (GITHUB_PAT, QUARTO_R, ...)
# unless told to read it.
RSCRIPT := R_ENVIRON_USER=$(HOME)/.Renviron .rvenv/bin/Rscript

export WEBSITE_DIR ?= $(HOME)/git/robjhyndman.com
export VAULT_DIR   ?= $(HOME)/Obsidian

# Everything that, if changed, requires tar_make() to do real work.
INPUTS := _targets.R _quarto.yml $(wildcard R/*.R) $(wildcard *.qmd) \
          $(wildcard _extensions/cv/*) rjhpubs.bib rjhreports.bib \
          github_r_repos.txt Grant_income.csv
PDFS   := RobHyndmanCV.pdf RobHyndman_1page.pdf RobHyndman_2page.pdf RobHyndman_3page.pdf

# The date target (Google Scholar citations, package downloads) refreshes daily,
# so the stamp is per-day: the first make each day always runs tar_make().
STAMPDIR := .make
STAMP    := $(STAMPDIR)/targets-$(shell date +%F)

default: targets papers

# Rebuild only if the day, an input or an output PDF has changed.
# (A missing PDF counts as out of date via the empty rule below.)
targets: $(STAMP)

$(STAMP): $(INPUTS) $(PDFS) $(STAMPDIR)/synced
	$(RSCRIPT) -e "targets::tar_make()"
	@rm -f $(STAMPDIR)/targets-*
	@touch $@

$(PDFS): ;

# Update the website's publication pages and the Obsidian notes from the bib files.
# Either is skipped on a machine that doesn't have it.
papers: targets
	@if [ -d $(WEBSITE_DIR) ]; then $(RSCRIPT) scripts/sync_bib_fields.R; fi
	@if [ -d $(VAULT_DIR) ]; then /usr/bin/python3 -I scripts/sync_all.py --apply; fi

# Only sync packages when the dependencies have changed (or: make sync)
$(STAMPDIR)/synced: rproj.toml rproj.lock | $(STAMPDIR)
	rig proj lock && rig proj sync
	@touch $@

$(STAMPDIR):
	@mkdir -p $@

sync:
	rig proj lock --upgrade && rig proj sync
	@mkdir -p $(STAMPDIR) && touch $(STAMPDIR)/synced

clean: 
	$(RSCRIPT) -e "targets::tar_destroy(destroy = 'objects')"
	@rm -f $(STAMPDIR)/targets-*
	@rm -rf $(HOME)/.cache/R/pkgmeta

.PHONY: default targets papers sync clean
