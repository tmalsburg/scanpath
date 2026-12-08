VERSION := $(shell sed -n 's/^Version: //p' scanpath/DESCRIPTION)
TARBALL := scanpath_$(VERSION).tar.gz

MANPAGES=scanpath/man/avg.group.dist.Rd scanpath/man/constant.vars.Rd scanpath/man/eyemovements.Rd scanpath/man/find.fixation.Rd scanpath/man/inverse.gnomonic.Rd scanpath/man/match.scanpath.Rd scanpath/man/plot_alignment.Rd scanpath/man/plot_scanpaths.Rd scanpath/man/rscasim.Rd scanpath/man/scanpath.Rd scanpath/man/scasim.Rd scanpath/man/which.centroid.Rd
RSOURCES=scanpath/R/fixsel.R scanpath/R/plot_scanpaths.R scanpath/R/scanpath.R
CSOURCES=scanpath/src/cscasim.c

all: $(TARBALL) Documentation/scanpath-manual.pdf

.PHONY: all build check manual install

build: $(TARBALL)

$(TARBALL): $(RSOURCES) $(CSOURCES) documentation.intermediate scanpath/DESCRIPTION scanpath/NAMESPACE
	R CMD build scanpath

check: $(TARBALL)
	R CMD check --as-cran $<

manual: Documentation/scanpath-manual.pdf

Documentation/scanpath-manual.pdf: check
	cp ./scanpath.Rcheck/scanpath-manual.pdf Documentation/scanpath-manual.pdf

$(MANPAGES): documentation.intermediate
.INTERMEDIATE=documentation.intermediate
documentation.intermediate: $(RSOURCES)
	cd scanpath; R -e 'library(roxygen2); roxygenize()'

install: $(TARBALL)
	R CMD INSTALL $(TARBALL)
