# magicsh

RACKET ?= racket

.PHONY: test test-rkt compile test-unit run clean

test: test-rkt

test-rkt: compile test-unit

compile:
	raco make main.rkt

test-unit:
	raco test tests/unit

run:
	$(RACKET) main.rkt

clean:
	find . -name compiled -type d -exec rm -rf {} + 2>/dev/null || true
