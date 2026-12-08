.PHONY: build test clean install grammar release

VIR    ?= $(CURDIR)/target/release/vir
RUNNER ?= $(CURDIR)/target/release/vir-virtue

# Install destination.  Mirrors install.sh (${VIRDANT_INSTALL_DIR:-$HOME/.virdant}).
PREFIX ?= $(HOME)/.virdant

# Everything the release build depends on: workspace manifests, the
# lockfile, and every source file in the workspace crates (including
# lib/*.vir, which wasm32.rs embeds via include_str!).  Re-evaluated at
# every make invocation, so newly added files are picked up too.
CARGO_SOURCES := Cargo.toml Cargo.lock \
	$(shell find virdant vir crates -type f) \
	$(wildcard lib/*.vir)

# `make build` stages a self-contained, deployable tree in build/virdant/
# with the runtime layout: bin/ (the `vir` dispatcher and `vir-*`
# companions), lib/ (the standard library packages), and assets/
# (project templates).  `vir` finds lib/ and assets/ relative to the
# executable, so this directory can be rsynced anywhere as-is.
#
# Both steps are stamped, so a no-change `make build` does nothing:
# cargo runs only when workspace sources changed, and staging runs only
# when the release build or lib/assets changed.
build: build/virdant/.staged

target/release/.build-stamp: $(CARGO_SOURCES)
	cargo build --release --workspace
	touch $@

# Copy of lib/ beside target/release (two levels above the test
# binaries), so `vir` finds the standard library during test runs.
target/lib/.copied: $(wildcard lib/*.vir)
	mkdir -p target/lib
	cp -r ./lib/* target/lib/
	touch $@

build/virdant/.staged: target/release/.build-stamp \
		$(wildcard lib/*.vir) $(shell find assets -type f)
	mkdir -p build/virdant/bin
	find ./target/release -maxdepth 1 -type f -executable -name 'vir*' -exec cp {} build/virdant/bin/ \;
	rsync --delete -a ./lib/    build/virdant/lib/
	rsync --delete -a ./assets/ build/virdant/assets/
	touch $@

# Cargo's build script places generated artifacts in OUT_DIR, which has the
# concrete form: target/<profile>/build/<crate>-<hash>/out/foo.grammar
# (for example: target/debug/build/virdant-5ca77787fdbb9ef7/out/syntax/virdant.grammar).
grammar:
	cargo build -p virdant
	cp $$(ls -t target/debug/build/virdant-*/out/syntax/virdant.grammar | head -n1) GRAMMAR.txt

test_runner: target/lib/.copied build/virdant/.staged
	$(RUNNER)
	@echo
	@echo "########################################"
	@echo "# RUNNER TESTS PASS"
	@echo "########################################"

# The standard entry point: Rust unit tests + the parallel test runner.
# The runner discovers every test.toml in the tree.  Depends on the same
# stamped targets as `make build`, so a no-change tree skips the
# release build entirely and goes straight to running tests.  There is
# deliberately no dev-profile workspace build: `cargo test` compiles
# only the library (for its unit tests) and the test binaries; the one
# test that spawns the `vir` dispatcher falls back to the release
# build (see vir_value_companion_discovery).
test: target/lib/.copied build/virdant/.staged
	@echo "########################################"
	@echo "RUNNING CARGO TESTS"
	@echo "########################################"
	@echo
	cargo test
	@echo
	@echo
	@echo "########################################"
	@echo "# RUNNING TESTS IN tests/ls/"
	@echo "########################################"
	@echo
	bash tests/ls/run.sh
	@echo
	@echo "########################################"
	@echo "# RUNNING TESTS IN tests/"
	@echo "########################################"
	@echo
	$(RUNNER)
	@echo
	@echo "########################################"
	@echo "# ALL TESTS PASS"
	@echo "########################################"

test_cli: install
	make -C tests/cli/ test

clean:
	cargo clean
	rm -rf build/virdant build/deb

# Copy the staged tree from `make build` into PREFIX.  --delete prunes
# files that no longer exist in the staging tree (removed binaries, lib
# packages, or assets).
install: build
	rsync --delete -a build/virdant/ $(PREFIX)/

release: build
	mkdir -p build/deb/virdant
	mkdir -p build/deb/virdant/DEBIAN
	mkdir -p build/deb/virdant/usr/local/bin
	mkdir -p build/deb/virdant/usr/lib/virdant
	cp -r ./build/virdant/bin/*    build/deb/virdant/usr/local/bin/
	cp -r ./build/virdant/lib      build/deb/virdant/usr/lib/virdant
	cp -r ./build/virdant/assets   build/deb/virdant/usr/lib/virdant/
	VERSION=$$(git branch --show-current); \
	echo "Package: virdant"                                   > build/deb/virdant/DEBIAN/control; \
	echo "Version: $${VERSION#v}"                             >> build/deb/virdant/DEBIAN/control; \
	echo "Section: devel"                                     >> build/deb/virdant/DEBIAN/control; \
	echo "Priority: optional"                                 >> build/deb/virdant/DEBIAN/control; \
	echo "Architecture: amd64"                                >> build/deb/virdant/DEBIAN/control; \
	echo "Maintainer: Vir Codificat <vircodificat@gmail.com>" >> build/deb/virdant/DEBIAN/control; \
	echo "Description: The Virdant Hardware Language"         >> build/deb/virdant/DEBIAN/control; \
	cd build/deb && dpkg-deb --root-owner-group --build virdant
