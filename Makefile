## Makefile

# This program is free software: you can redistribute it and/or modify
# it under the terms of the Affero GNU General Public License as
# published by the Free Software Foundation, either version 3 of the
# License, or (at your option) any later version.

# This program is distributed in the hope that it will be useful, but
# WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the Affero
# GNU General Public License for more details.

# You should have received a copy of the Affero GNU General Public License
# along with this program.  If not, see <https://www.gnu.org/licenses/>.


all:

include Makefunc.mk

JSONS :=  shingeta-layout-1.json
JSONS  += coshigeta-layout-1.json

DIRS := json

DOCKER := docker run --rm -v $$(pwd)/:/.make
EMACS  := conao3/emacs:alpine-min-26.2

##################################################

.PHONY: all make-json
all: make-json

##############################

$(DIRS):
	mkdir -p $@

make-json: json $(JSONS:%=json/%)

json/shingeta-layout-1.json: karabiner-rule.el
	$(DOCKER) $(EMACS) emacs --batch -l /.make/$< --eval='(karabiner-rule-print-json shingeta-1 us)' > $@

json/coshigeta-layout-1.json: karabiner-rule.el
	$(DOCKER) $(EMACS) emacs --batch -l /.make/$< --eval='(karabiner-rule-print-json coshigeta-1 us)' > $@

##############################

docker-pull:
	docker pull $(EMACS)

clean:
	rm -rf el-get elpa $(DIRS)

# Keep EMACS as the Docker image selector for the existing build targets.
EMACS_BIN ?= emacs

.PHONY: check
check:
	@set -eu; \
	  tmp=$$(mktemp -d "$$(pwd)/.check.XXXXXX"); \
	  trap 'rm -rf -- "$$tmp"' EXIT; \
	  cp karabiner-rule.el tests/karabiner-rule-test.el "$$tmp/"; \
	  "$(EMACS_BIN)" -Q --batch -L "$$tmp" \
	    --eval '(setq byte-compile-error-on-warn t)' \
	    -f batch-byte-compile "$$tmp/karabiner-rule.el" "$$tmp/karabiner-rule-test.el"; \
	  "$(EMACS_BIN)" -Q --batch -L "$$tmp" \
	    -l "$$tmp/karabiner-rule-test.elc" -f ert-run-tests-batch-and-exit
