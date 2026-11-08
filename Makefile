.PHONY: build test clean install grammar release

VIR    ?= $(CURDIR)/target/release/vir
RUNNER ?= $(CURDIR)/target/release/vir-virtue

# Optional cargo features for the simulator build (branch knob
# 0e186f0, e.g. `make build VIR_FEATURES=virdant/jit` for the Cranelift
# replay-phase backend, or `virdant/sim-profile` for the phase
# counters).  Empty by default: the JIT backend is not on by default in
# this tree.
VIR_FEATURES ?=

build: virdant/target/lib
	cargo build --release -p vir $(if $(VIR_FEATURES),--features $(VIR_FEATURES),)

# Cargo's build script places generated artifacts in OUT_DIR, which has the
# concrete form: target/<profile>/build/<crate>-<hash>/out/foo.grammar
# (for example: target/debug/build/virdant-5ca77787fdbb9ef7/out/syntax/virdant.grammar).
grammar:
	cargo build -p virdant
	cp $$(ls -t target/debug/build/virdant-*/out/syntax/virdant.grammar | head -n1) GRAMMAR.txt

virdant/target/lib:
	mkdir -p target/lib
	cp -r ./lib/* target/lib/

test_runner: virdant/target/lib build
	$(RUNNER)
	@echo
	@echo "########################################"
	@echo "# RUNNER TESTS PASS"
	@echo "########################################"

# The standard entry point: Rust unit tests + the parallel test runner.
# The runner discovers every test.toml in the tree.
test: virdant/target/lib build
	@echo "########################################"
	@echo "RUNNING CARGO TESTS"
	@echo "########################################"
	@echo
	# The debug build is needed for integration tests that spawn the
	# companion binaries from the same directory (e.g. vir-value's
	# companion-discovery test): `cargo test` only guarantees the test's
	# own package's binary in the debug profile.
	cargo build --workspace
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

install: build
	mkdir -p ${HOME}/.local/virdant/bin
	mkdir -p ${HOME}/.local/virdant/lib
	mkdir -p ${HOME}/.local/virdant/assets
	find ./target/release -maxdepth 1 -type f -executable -name 'vir*' -exec cp {} ${HOME}/.local/virdant/bin/ \;
	cp -r ./lib/* ${HOME}/.local/virdant/lib/
	cp -r ./assets/* ${HOME}/.local/virdant/assets/

release: build
	mkdir -p build/deb/virdant
	mkdir -p build/deb/virdant/DEBIAN
	mkdir -p build/deb/virdant/usr/local/bin
	mkdir -p build/deb/virdant/usr/lib/virdant
	cp -r ./target/release/vir     build/deb/virdant/usr/local/bin/
	cp -r ./target/release/vir-run build/deb/virdant/usr/local/bin/
	cp -r ./target/release/vir-ls build/deb/virdant/usr/local/bin/
	cp -r ./lib                    build/deb/virdant/usr/lib/virdant
	cp -r ./assets                 build/deb/virdant/usr/lib/virdant/
	VERSION=$$(git branch --show-current); \
	echo "Package: virdant"                                   > build/deb/virdant/DEBIAN/control; \
	echo "Version: $${VERSION#v}"                             >> build/deb/virdant/DEBIAN/control; \
	echo "Section: devel"                                     >> build/deb/virdant/DEBIAN/control; \
	echo "Priority: optional"                                 >> build/deb/virdant/DEBIAN/control; \
	echo "Architecture: amd64"                                >> build/deb/virdant/DEBIAN/control; \
	echo "Maintainer: Vir Codificat <vircodificat@gmail.com>" >> build/deb/virdant/DEBIAN/control; \
	echo "Description: The Virdant Hardware Language"         >> build/deb/virdant/DEBIAN/control; \
	cd build/deb && dpkg-deb --root-owner-group --build virdant
