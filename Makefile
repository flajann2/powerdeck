# =============================================================================
# Makefile for PowerDeck (wraps cabal, README export, AUR, Flatpak)
# =============================================================================
# Run `make help` for the full list. Common ones:
#   make                  # Build powerdeck and powerdeck-ui
#   make run              # Build and open the window
#   make test             # Run the test suite (LATENCY=0: without timing key presses)
#   make doctor           # Check that the deck answers
#   make install          # Install for this user, and start it with the session
#   make readme           # Export README.org -> .github/README.md
#   make upload-candidate # Hackage candidate (check it on the web, then:)
#   make publish          # Publish the release on Hackage
#   make release          # Check, tag, push tag, publish to the AUR
#   make aur-test         # Build the AUR package in a scratch copy
#   make flatpak          # Build and install your own Flatpak (not Flathub's)
#   make clean
#
# The master PKGBUILD lives in packaging/aur/$(PKG_NAME)/; the AUR clone in
# $(AUR_ROOT)/$(PKG_NAME)/ is only ever written by this Makefile.
#
# Releasing (what master is, see REV below):
#   1. bump version: in powerdeck.cabal, and a ChangeLog.org entry
#   2. make readme changelog, then commit, move master there and push it
#   3. make release
# =============================================================================

PKG_NAME      ?= powerdeck
CLI_NAME      := powerdeck
EXE_NAME      := powerdeck-ui
CABAL_FILE    := $(PKG_NAME).cabal

# Version from the .cabal file
VERSION := $(shell grep -m1 '^version:' $(CABAL_FILE) | cut -d: -f2 | tr -d ' \t')
TAG     := v$(VERSION)
TARBALL := dist/$(PKG_NAME)-$(VERSION).tar.gz
SDIST   := dist-newstyle/sdist/$(PKG_NAME)-$(VERSION).tar.gz

GITHUB_REMOTE ?= github

# What to release. In a jj repository git's HEAD is the parent of the working
# copy, which need not be what you are looking at, so name the branch there.
REV ?= $(if $(wildcard .jj),master,HEAD)
AUR_ROOT      ?= /development/aur
PKGREL        ?= 1
AUR_SRC       := packaging/aur/$(PKG_NAME)
AUR_DEST      := $(AUR_ROOT)/$(PKG_NAME)

# The already built package, powerdeck-bin. BIN_PKGREL goes up when it has to be
# rebuilt for the same version, because Arch changed a library.
GITHUB_REPO   ?= flajann2/powerdeck
BIN_PKGREL    ?= 1
BIN_NAME      := $(PKG_NAME)-$(VERSION)-$(BIN_PKGREL)-linux-x86_64
BIN_TARBALL   := dist/$(BIN_NAME).tar.gz
BIN_PKG       ?=
AUR_BIN_SRC   := packaging/aur/$(PKG_NAME)-bin
AUR_BIN_DEST  := $(AUR_ROOT)/$(PKG_NAME)-bin

FLATPAK_ID    := de.atomlogik.PowerDeck
FLATPAK_DIR   := packaging/flatpak
FLATPAK_YAML  := $(FLATPAK_DIR)/$(FLATPAK_ID).yaml
FLATPAK_OWN   := $(FLATPAK_DIR)/personal.yaml
FLATPAK_META  := packaging/$(FLATPAK_ID).metainfo.xml
FLATPAK_ARCH  ?= --arch x86_64
FLATHUB_REPO  := https://dl.flathub.org/repo/flathub.flatpakrepo
FLATHUB_DIR   ?= ../flathub
FLATPAK_BUILD := build-flatpak

JOBS          ?= $(shell nproc)
ARGS          ?=
# PLUGINS=1 builds in the plugin router, which needs GHC 9.4 or later, and ZeroMQ.
PLUGINS       ?=
PROJECT       := $(if $(PLUGINS),--project-file=cabal.plugins.project)

README_ORG    := README.org
README_MD     := .github/README.md

.DEFAULT_GOAL := build
.PHONY: help version deps build run background example-plugin pages doctor test check install uninstall \
        readme readme-check dist tag tag-push \
        changelog sdist upload-candidate publish docs-candidate docs-publish \
        aur-prepare aur-check aur-test aur-publish release tag-check \
        bin-tarball bin-upload aur-bin-prepare aur-bin-test aur-bin-publish \
        packages \
        flatpak flatpak-run flatpak-remove metainfo-check \
        flatpak-manifest flatpak-sources flathub-build flatpak-lint flathub \
        clean clean-aur distclean

# ---------------------------------------------------------------- info -------

help: ## List the targets
	@awk 'BEGIN {FS = ":.*## "} /^[a-zA-Z_-]+:.*## / {printf "  \033[36m%-17s\033[0m %s\n", $$1, $$2}' $(MAKEFILE_LIST)

version: ## Print the version from the .cabal file
	@echo $(VERSION)

deps: ## Install what it needs to build and run (Arch, via aura)
	aura -S --needed gtk4 hidapi libwebp pango librsvg wayland libxkbcommon wtype cabal-install pandoc namcap github-cli

# --------------------------------------------------------------- build -------

build: ## Build powerdeck and powerdeck-ui
	cabal build $(PROJECT) exe:$(CLI_NAME) exe:$(EXE_NAME) -j$(JOBS)

run: ## Build and open the window
	cabal run $(PROJECT) exe:$(EXE_NAME) -- $(ARGS)

background: ## Build and run without the window, only the icon in the status bar
	cabal run $(PROJECT) exe:$(EXE_NAME) -- --background

example-plugin: ## Run the example plugin (PowerDeck must be running with PLUGINS=1)
	cabal run --project-file=cabal.plugins.project exe:powerdeck-example-plugin

pages: ## List every page (ARGS="--pictures DIR" draws them too)
	cabal run exe:$(CLI_NAME) -- pages $(ARGS)

doctor: ## Check that the deck answers (quit PowerDeck first)
	cabal run exe:$(CLI_NAME) -- doctor

test: ## Run the test suite; LATENCY=0 leaves out how fast key presses arrive
	cabal test $(PROJECT) $(if $(filter 0,$(LATENCY)),--flags=-latency) --test-show-details=direct

check: ## cabal check (package metadata)
	cabal check

install: ## Install for this user, with launcher entry, and start it with the session
	PLUGINS=$(PLUGINS) ./install.sh

uninstall: ## Undo make install; settings stay
	./install.sh --remove

# -------------------------------------------------------------- README -------
# GitHub shows .github/README.md in preference to README.org.

# Links in .github/README.md resolve from .github/, so relative links to
# files in the repo (docs/x.png) are made root-relative (/docs/x.png).
# In README.org, write them relative: [[file:docs/images/x.png]].
README_GEN = pandoc $(README_ORG) -f org -t gfm --wrap=none | \
  sed -E 's\#\]\((\./)?(docs|packaging|app|src|test|ui)/\#](/\2/\#g'

README_PLAIN = sed -E 's/^``` ?[a-z]+$$/```/; /^\|/{s/ +\|/ |/g; s/-+/-/g; s/\| +/| /g}'

$(README_MD): $(README_ORG)
	@mkdir -p $(dir $@)
	$(README_GEN) > $@

readme: $(README_MD) ## Export README.org to .github/README.md

readme-check: ## Fail if .github/README.md doesn't match README.org
	@# compares contents, not timestamps: checkouts (jj new, git checkout)
	@# rewrite both files with arbitrary relative times
	@# Versions of pandoc differ in how they pad tables and mark code, so that
	@# does not count.
	@want="$$($(README_GEN) | $(README_PLAIN))"; \
	  [ -n "$$want" ] && [ "$$want" = "$$($(README_PLAIN) $(README_MD))" ] || \
	  { echo "$(README_MD) is out of date; run 'make readme' and commit."; exit 1; }

# ------------------------------------------------------------- release -------

dist: ## Source tarball of what would be released
	@mkdir -p dist
	git archive --format=tar.gz --prefix=$(PKG_NAME)-$(VERSION)/ -o $(TARBALL) $(REV)
	@echo "Created $(TARBALL)"

tag-check: ## Check that what would be tagged is these files, and is on GitHub
	@git diff --quiet $(REV) || \
	  { echo "These files are not the same as $(REV); commit, or move $(REV), first."; exit 1; }
	@test "$$(git ls-remote $(GITHUB_REMOTE) refs/heads/master | cut -f1)" = "$$(git rev-parse $(REV))" || \
	  { echo "$(REV) is not what master is on $(GITHUB_REMOTE); push or fetch first."; exit 1; }

tag: tag-check ## Tag master as v<version>
	@git rev-parse -q --verify refs/tags/$(TAG) >/dev/null && \
	  { echo "Tag $(TAG) already exists; bump the version in $(CABAL_FILE)."; exit 1; } || true
	git tag -a $(TAG) -m "Release $(VERSION)" $(REV)
	@echo "Tagged $(TAG) on $$(git rev-parse --short $(REV))"

tag-push: ## Push the tag to GitHub
	git push $(GITHUB_REMOTE) $(TAG)

# ------------------------------------------------------------- Hackage -------
# Hackage shows a Markdown changelog, not an .org one.

changelog: ## Convert ChangeLog.org to CHANGELOG.md (for Hackage)
	pandoc ChangeLog.org -f org -t gfm --wrap=none -o CHANGELOG.md

sdist: changelog readme ## cabal check, then the Hackage source tarball
	cabal check
	cabal sdist
	@echo "Created $(SDIST)"

upload-candidate: sdist ## Upload as a Hackage candidate (not public)
	cabal upload $(SDIST)
	@echo "Check https://hackage.haskell.org/package/$(PKG_NAME)-$(VERSION)/candidate"

publish: sdist ## Publish the release on Hackage (permanent; asks first)
	@printf "Publish $(PKG_NAME) $(VERSION) on Hackage? This can't be undone. [y/N] "; \
	  read ans; [ "$$ans" = "y" ] || { echo "Aborted."; exit 1; }
	cabal upload --publish $(SDIST)

# Hackage's builders may lack the C libraries, so the docs can be built here
# and uploaded.
docs-candidate: ## Build Haddock docs and upload them to the candidate
	cabal haddock lib:$(PKG_NAME) --haddock-for-hackage
	cabal upload -d dist-newstyle/$(PKG_NAME)-$(VERSION)-docs.tar.gz

docs-publish: ## Build Haddock docs and upload them to the published release
	cabal haddock lib:$(PKG_NAME) --haddock-for-hackage
	cabal upload -d --publish dist-newstyle/$(PKG_NAME)-$(VERSION)-docs.tar.gz

# ----------------------------------------------------------------- AUR -------

aur-prepare: ## Set pkgver, update checksums and .SRCINFO in the AUR clone
	@test -d $(AUR_DEST)/.git || \
	  { echo "No AUR clone at $(AUR_DEST); run:"; \
	    echo "  git -c init.defaultBranch=master clone ssh://aur@aur.archlinux.org/$(PKG_NAME).git $(AUR_DEST)"; exit 1; }
	@git ls-remote --exit-code --tags $(GITHUB_REMOTE) $(TAG) >/dev/null || \
	  { echo "$(TAG) is not on $(GITHUB_REMOTE); run 'make tag tag-push' first."; exit 1; }
	sed -i -E 's/^pkgver=.*/pkgver=$(VERSION)/; s/^pkgrel=.*/pkgrel=$(PKGREL)/' $(AUR_SRC)/PKGBUILD
	cp $(AUR_SRC)/PKGBUILD $(AUR_DEST)/PKGBUILD
	cd $(AUR_DEST) && updpkgsums && makepkg --printsrcinfo > .SRCINFO
	cp $(AUR_DEST)/PKGBUILD $(AUR_SRC)/PKGBUILD
	@echo "$(PKG_NAME) $(VERSION)-$(PKGREL) ready in $(AUR_DEST); checksum copied back to $(AUR_SRC)"

aur-check: ## Lint the PKGBUILD with namcap
	namcap $(AUR_SRC)/PKGBUILD

aur-test: aur-prepare ## Build the package in a scratch copy and lint it
	@tmp=$$(mktemp -d) && cp $(AUR_DEST)/PKGBUILD $$tmp/ && \
	  cd $$tmp && makepkg -sf --noconfirm && namcap *.pkg.tar.zst; \
	  status=$$?; rm -rf $$tmp; exit $$status

aur-publish: readme-check aur-prepare ## Commit and push to the AUR (asks first)
	@cd $(AUR_DEST) && git --no-pager diff --stat && git --no-pager diff
	@printf "Push $(PKG_NAME) $(VERSION)-$(PKGREL) to the AUR? [y/N] "; \
	  read ans; [ "$$ans" = "y" ] || { echo "Aborted."; exit 1; }
	cd $(AUR_DEST) && git add PKGBUILD .SRCINFO && \
	  git commit -m "Update to $(VERSION)-$(PKGREL)" && git push

release: tag-check readme-check build test ## Tag, push tag, publish to the AUR (asks first)
	@printf "Release $(VERSION): tag $$(git rev-parse --short $(REV)) as $(TAG) and push? [y/N] "; \
	  read ans; [ "$$ans" = "y" ] || { echo "Aborted."; exit 1; }
	$(MAKE) tag tag-push
	$(MAKE) aur-publish

# ------------------------------------------------------------- AUR -bin ------
# Takes what the powerdeck package builds from the tag, puts it on the GitHub
# release, and publishes powerdeck-bin, which only downloads and installs it.

bin-tarball: $(BIN_TARBALL) ## Build the tag as a package, and make a tarball of its files

# BIN_PKG=<file> uses a package that is already built.
$(BIN_TARBALL):
	@set -e; tmp=$$(mktemp -d); trap 'rm -rf "$$tmp"' EXIT; pkg="$(BIN_PKG)"; \
	  if [ -z "$$pkg" ]; then \
	    grep -qx 'pkgver=$(VERSION)' $(AUR_SRC)/PKGBUILD || \
	      { echo "$(AUR_SRC)/PKGBUILD is not for $(VERSION); run 'make aur-prepare' first."; exit 1; }; \
	    cp $(AUR_SRC)/PKGBUILD "$$tmp/"; \
	    (cd "$$tmp" && PKGDEST="$$tmp" PKGEXT=.pkg.tar.zst makepkg -s --noconfirm); \
	    pkg=$$(ls "$$tmp"/*.pkg.tar.zst); \
	  fi; \
	  mkdir -p dist "$$tmp/out/$(BIN_NAME)"; \
	  tar -xf "$$pkg" -C "$$tmp/out/$(BIN_NAME)" usr; \
	  tar -czf "$$tmp/done.tar.gz" --owner=0 --group=0 --sort=name -C "$$tmp/out" $(BIN_NAME); \
	  mv "$$tmp/done.tar.gz" $@
	@echo "Created $@"

# What is already there stays: replacing it would break the checksum of a
# package people may be installing.
bin-upload: ## Put the tarball on the GitHub release (asks first)
	@command -v gh >/dev/null || { echo "Needs GitHub's gh: aura -S github-cli, then gh auth login"; exit 1; }
	@gh auth status >/dev/null 2>&1 || { echo "Not signed in to GitHub; run 'gh auth login' first."; exit 1; }
	@git ls-remote --exit-code --tags $(GITHUB_REMOTE) $(TAG) >/dev/null || \
	  { echo "$(TAG) is not on $(GITHUB_REMOTE); run 'make tag tag-push' first."; exit 1; }
	@if gh release view $(TAG) -R $(GITHUB_REPO) --json assets -q '.assets[].name' 2>/dev/null | \
	    grep -qxF $(BIN_NAME).tar.gz; then \
	  echo "$(BIN_NAME).tar.gz is already on the release."; exit 0; \
	fi; \
	$(MAKE) bin-tarball || exit 1; \
	printf "Put $(BIN_NAME).tar.gz on the public GitHub release $(TAG)? [y/N] "; \
	read ans; [ "$$ans" = "y" ] || { echo "Aborted."; exit 1; }; \
	gh release view $(TAG) -R $(GITHUB_REPO) >/dev/null 2>&1 || \
	  gh release create $(TAG) -R $(GITHUB_REPO) --verify-tag --title "PowerDeck $(VERSION)" \
	    --notes "What changed: https://github.com/$(GITHUB_REPO)/blob/$(TAG)/CHANGELOG.md" || exit 1; \
	gh release upload $(TAG) $(BIN_TARBALL) -R $(GITHUB_REPO)

aur-bin-prepare: bin-upload ## Set version, checksum and .SRCINFO in the -bin AUR clone
	@test -d $(AUR_BIN_DEST)/.git || \
	  { echo "No AUR clone at $(AUR_BIN_DEST); run:"; \
	    echo "  git -c init.defaultBranch=master clone ssh://aur@aur.archlinux.org/$(PKG_NAME)-bin.git $(AUR_BIN_DEST)"; exit 1; }
	sed -i -E 's/^pkgver=.*/pkgver=$(VERSION)/; s/^pkgrel=.*/pkgrel=$(BIN_PKGREL)/' $(AUR_BIN_SRC)/PKGBUILD
	cp $(AUR_BIN_SRC)/PKGBUILD $(AUR_BIN_DEST)/PKGBUILD
	cd $(AUR_BIN_DEST) && updpkgsums && makepkg --printsrcinfo > .SRCINFO
	cp $(AUR_BIN_DEST)/PKGBUILD $(AUR_BIN_SRC)/PKGBUILD
	@echo "$(PKG_NAME)-bin $(VERSION)-$(BIN_PKGREL) ready in $(AUR_BIN_DEST); checksum copied back to $(AUR_BIN_SRC)"

aur-bin-test: aur-bin-prepare ## Build the -bin package in a scratch copy and lint it
	@tmp=$$(mktemp -d) && cp $(AUR_BIN_DEST)/PKGBUILD $$tmp/ && \
	  cd $$tmp && PKGDEST=$$tmp PKGEXT=.pkg.tar.zst makepkg -sf --noconfirm && namcap *.pkg.tar.zst; \
	  status=$$?; rm -rf $$tmp; exit $$status

aur-bin-publish: aur-bin-prepare ## Commit and push powerdeck-bin to the AUR (asks first)
	cd $(AUR_BIN_DEST) && git add PKGBUILD .SRCINFO && git --no-pager diff --cached
	@printf "Push $(PKG_NAME)-bin $(VERSION)-$(BIN_PKGREL) to the AUR? [y/N] "; \
	  read ans; [ "$$ans" = "y" ] || { echo "Aborted."; exit 1; }
	cd $(AUR_BIN_DEST) && git commit -m "Update to $(VERSION)-$(BIN_PKGREL)" && git push

# -------------------------------------------------------- .deb and .rpm ------
# GitHub makes these when a release is published, on Ubuntu 24.04: see
# .github/workflows/packages.yml. Built on Arch they would run nowhere older, so
# this refuses if the programs need a newer glibc than Ubuntu 24.04 has.

LINUX_ROOT := dist/linux
GLIBC_MAX  := 2.39

packages: ## Make the .deb and .rpm (needs nfpm, and Ubuntu 24.04)
	cabal build exe:$(CLI_NAME) exe:$(EXE_NAME) -j$(JOBS) --ghc-options='-optl-Wl,-z,relro,-z,now -optl-Wl,--as-needed'
	rm -rf $(LINUX_ROOT)
	@set -e; for exe in $(CLI_NAME) $(EXE_NAME); do \
	  bin="$$(cabal list-bin "exe:$$exe" --ghc-options='-optl-Wl,-z,relro,-z,now -optl-Wl,--as-needed')"; \
	  install -Dm755 "$$bin" "$(LINUX_ROOT)/usr/bin/$$exe"; \
	  strip "$(LINUX_ROOT)/usr/bin/$$exe"; \
	  needs="$$(objdump -T "$(LINUX_ROOT)/usr/bin/$$exe" | grep -oE 'GLIBC_[0-9.]+' | sed 's/GLIBC_//' | sort -V | tail -1)"; \
	  echo "$$exe needs glibc $$needs"; \
	  test "$$(printf '%s\n' "$$needs" $(GLIBC_MAX) | sort -V | tail -1)" = $(GLIBC_MAX) || \
	    { echo "That is newer than $(GLIBC_MAX): build on Ubuntu 24.04, as GitHub does."; exit 1; }; \
	done
	install -Dm644 packaging/$(FLATPAK_ID).desktop -t $(LINUX_ROOT)/usr/share/applications
	install -Dm644 packaging/$(FLATPAK_ID).svg -t $(LINUX_ROOT)/usr/share/icons/hicolor/scalable/apps
	install -Dm644 $(FLATPAK_META) -t $(LINUX_ROOT)/usr/share/metainfo
	install -Dm644 packaging/70-powerdeck.rules -t $(LINUX_ROOT)/usr/lib/udev/rules.d
	install -Dm644 packaging/powerdeck.service -t $(LINUX_ROOT)/usr/lib/systemd/user
	sed -i 's|^ExecStart=.*/powerdeck-ui|ExecStart=/usr/bin/powerdeck-ui|' $(LINUX_ROOT)/usr/lib/systemd/user/powerdeck.service
	install -Dm644 README.org -t $(LINUX_ROOT)/usr/share/doc/$(PKG_NAME)
	install -Dm644 LICENSE $(LINUX_ROOT)/usr/share/doc/$(PKG_NAME)/copyright
	VERSION=$(VERSION) nfpm package --config packaging/linux/nfpm.yaml --packager deb --target dist/
	VERSION=$(VERSION) nfpm package --config packaging/linux/nfpm.yaml --packager rpm --target dist/

# ------------------------------------------------------------- flatpak -------
# For your own computer. Needs flatpak 1.16 or later, and flatpak-builder.

flatpak: ## Build your own Flatpak and install it for this user
	flatpak remote-add --user --if-not-exists flathub $(FLATHUB_REPO)
	flatpak-builder --user --install --force-clean \
	  --install-deps-from=flathub $(FLATPAK_BUILD) $(FLATPAK_OWN)

flatpak-run: ## Run the installed Flatpak
	flatpak run $(FLATPAK_ID) $(ARGS)

flatpak-remove: ## Uninstall the Flatpak; settings stay
	flatpak uninstall --user $(FLATPAK_ID)

metainfo-check: ## Check the store listing and the launcher entry
	appstreamcli validate --no-net $(FLATPAK_META)
	desktop-file-validate packaging/$(FLATPAK_ID).desktop

# ------------------------------------------------------------- Flathub -------
# Flathub's manifest, $(FLATPAK_YAML), is
# not here yet, and has to be made without AI: Flathub accepts no AI-written
# or AI-assisted manifests. $(FLATPAK_DIR)/README.org says what it must cover.
# $(FLATPAK_OWN) is no starting point for it.
# haskell-sources.yaml is generated by cabal-flatpak from cabal's build plan:
# rerun flatpak-sources whenever a dependency changes.

flatpak-manifest:
	@test -f $(FLATPAK_YAML) || { echo "Write $(FLATPAK_YAML) first; see $(FLATPAK_DIR)/README.org."; exit 1; }

flatpak-sources: ## Regenerate Flathub's haskell-sources.yaml (needs cabal-flatpak 1.0, cabal 3.18.1)
	cabal build exe:$(CLI_NAME) exe:$(EXE_NAME) --dry-run --disable-tests --disable-benchmarks
	cabal-flatpak generate --dependencies --force $(FLATPAK_ARCH)
	mv haskell-sources.yaml $(FLATPAK_DIR)/haskell-sources.yaml

flathub-build: flatpak-manifest ## Build Flathub's Flatpak and install it for this user
	flatpak remote-add --user --if-not-exists flathub $(FLATHUB_REPO)
	flatpak-builder --user --install --force-clean \
	  --install-deps-from=flathub $(FLATPAK_BUILD) $(FLATPAK_YAML)

flatpak-lint: flatpak-manifest ## Lint the manifest and metainfo (Flathub's linter)
	flatpak run --command=flatpak-builder-lint org.flatpak.Builder manifest $(FLATPAK_YAML)
	flatpak run --command=flatpak-builder-lint org.flatpak.Builder appstream $(FLATPAK_META)

flathub: flatpak-manifest ## Copy the manifest and sources into $(FLATHUB_DIR) (your flathub/flathub fork)
	@test -d $(FLATHUB_DIR)/.git || { echo "No git repo at $(FLATHUB_DIR); clone your fork of flathub/flathub there."; exit 1; }
	cp $(FLATPAK_YAML) $(FLATPAK_DIR)/haskell-sources.yaml $(FLATHUB_DIR)/
	@echo "Staged in $(FLATHUB_DIR); commit there and open the PR yourself, against the new-pr branch."

# ---------------------------------------------------------------- clean ------

clean: ## Remove build products
	cabal clean

clean-aur: ## Remove makepkg leftovers from the AUR clone
	-cd $(AUR_DEST) && rm -rf src pkg *.tar.gz *.pkg.tar.zst
	-cd $(AUR_BIN_DEST) && rm -rf src pkg *.tar.gz *.pkg.tar.zst

distclean: clean clean-aur ## clean, plus dist/
	rm -rf dist $(FLATPAK_BUILD) .flatpak-builder
