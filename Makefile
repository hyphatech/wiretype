SWITCH ?= wiretype
OPAM = opam exec --switch=$(SWITCH) --

DOCS_PORT ?= 4321
# The reference is odoc's, for wiretype's own packages and nothing under them.
REFERENCE = wiretype ppx_wiretype odoc.support

.DEFAULT_GOAL := help
.PHONY: help setup build test test-zod lint fmt bench docs docs-serve release

help: ## list targets
	@grep -hE '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) \
	  | awk 'BEGIN {FS = ":.*?## "}; {printf "  %-10s %s\n", $$1, $$2}'

setup: ## create the switch and install dependencies
	@command -v bun >/dev/null 2>&1 || echo "The Zod rows and the documentation site need Bun 1.3 or later."
	@opam switch list --short | grep -qx $(SWITCH) || opam switch create $(SWITCH) --empty -y
	opam repo add open-opam https://github.com/open-opam/opam-repository.git --switch=$(SWITCH) --rank=1
	opam install . --switch=$(SWITCH) --deps-only --with-test --with-dev-setup -y
	cd test/zod && bun install --frozen-lockfile

build: ## build everything
	$(OPAM) dune build @all

test: test-zod ## run the tests
	$(OPAM) dune test --force

# The kinds' rows as Zod reads them, beside the OCaml suite's.
test-zod: ## run the kinds' rows through Zod
	cd test/zod && bun test

# Release is the profile opam installs with. litany holds the code to
# Hypha's rules, as the litany file selects them.
lint: ## check formatting, docs, the release build and Hypha's rules
	$(OPAM) dune build @all @fmt @doc
	$(OPAM) dune build --profile release @all
	$(OPAM) litany check

fmt: ## format the code
	$(OPAM) dune fmt

# In the release profile, which is what a user's program runs, in processes
# of their own: `make bench ARGS='--only toml --processes 3'` for fewer rows
# and processes, as before and after a change. Where samply is installed,
# each of wiretype's rows is profiled too, and the findings say where its
# time and its words go.
bench: ## measure reading and writing JSON and TOML beside the libraries that do the same
	$(OPAM) dune exec --profile release bench/bench.exe -- $(ARGS)

docs/node_modules: docs/package.json docs/bun.lock
	cd docs && bun install --frozen-lockfile
	@touch docs/node_modules

# odoc's reference from the .mli files is copied into public/, which
# Starlight serves as it is, since it cannot read an .mli; then the site,
# whose pages import each example with ?raw into Starlight's <Code>.
docs: docs/node_modules ## build the documentation site
	$(OPAM) dune build @doc
	rm -rf docs/public/reference
	mkdir -p docs/public/reference
	cd _build/default/_doc/_html && cp -R $(REFERENCE) $(CURDIR)/docs/public/reference/
	chmod -R u+w docs/public/reference
	cd docs && bun --bun astro build

# The built site, as Pages serves it: Pagefind's index exists only in a
# build, and a page served as it changes loads its styles after its text.
docs-serve: docs ## serve the built documentation site
	cd docs && bun --bun astro preview --open --port $(DOCS_PORT)

release: ## tag VERSION and make its release
	open-opam release $(VERSION)
