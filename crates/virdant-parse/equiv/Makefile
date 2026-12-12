REF_GRAMMAR := ../virdant.grammar
PROD_GRAMMAR := ../virdant.prod.grammar
GENERATED_DIR := Equiv/Generated
GENERATED := $(addprefix $(GENERATED_DIR)/,Tok.lean Ref.lean Prod.lean SameName.lean)

.PHONY: all proof report clean

all: proof

$(GENERATED) &: gen.py $(REF_GRAMMAR) $(PROD_GRAMMAR)
	python3 gen.py $(REF_GRAMMAR) $(PROD_GRAMMAR) $(GENERATED_DIR)

proof: $(GENERATED)
	@if ! lake build Equiv; then \
		lake build equiv >/dev/null 2>&1 && .lake/build/bin/equiv | grep -v "^ok"; \
		exit 1; \
	fi
	@echo "Proved: virdant.grammar is a sublanguage of virdant.prod.grammar"

report: $(GENERATED)
	lake build equiv
	.lake/build/bin/equiv

clean:
	rm -rf .lake/build
