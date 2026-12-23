RACKET ?= racket

.PHONY: compile test test-unit run run-repl clean

compile:
	raco make demo.rkt repl.rkt magicsh/docs/helper-main.rkt tests/*.rkt

test: compile test-unit

test-unit:
	raco test tests

run:
	$(RACKET) demo.rkt

run-repl:
	$(RACKET) repl.rkt

clean:
	find . -name compiled -type d -exec rm -rf {} + 2>/dev/null || true
