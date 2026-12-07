default:
	@echo quick [roxy install], build, check, biocCheck

quick:	roxy install

all:  roxy vig build install check

roxy:
	R -e "devtools::document()"

vig:
	R -e "devtools::build_vignettes()"


build:
	(cd ..; R CMD build igvR)

install:
	(cd ..; R CMD INSTALL --no-test-load igvR)

check:
	(cd ..; R CMD check --no-manual --ignore-vignettes `ls -t igvR_* | head -1`)

check.complete:
	(cd ..; R CMD check `ls -t igvR_* | head -1`)

biocCheck:
	(cd ..; R CMD BiocCheck `ls -t igvR_* | head -1`)

test:
	Rscript -e 'testthat::test_local()'

site:
	R -e "devtools::build_site()"

rstudio:
	open -a Rstudio  inst/unitTests/childrensDemo.R

check-podman:
	podman run --rm -v $$(pwd):/pkg -w /pkg igvr-test-env /bin/bash -c "Rscript run_local_ci.R"

test-podman:
	podman run --rm -v $$(pwd):/pkg -w /pkg igvr-test-env /bin/bash -c \
	  "Rscript -e 'testthat::test_local()'"

build-test-env:
	podman build -t igvr-test-env -f Containerfile .
