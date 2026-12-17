# magicsh

RACKET ?= racket

.PHONY: test test-rkt compile test-unit test-pty run clean

test: test-rkt

test-rkt: compile test-unit test-pty

compile:
	raco make main.rkt demo/repl-demo.rkt demo/handoff-driver.rkt

test-unit:
	raco test tests/unit

test-pty:
	python3 tests/pty/pty-demo.py
	python3 tests/pty/pty-shell.py
	python3 tests/pty/pty-handoff.py
	python3 tests/pty/pty-jobs.py
	python3 tests/pty/pty-signals.py
	python3 tests/pty/pty-sexp.py

run:
	$(RACKET) main.rkt

clean:
	find . -name compiled -type d -exec rm -rf {} + 2>/dev/null || true
	find . -name __pycache__ -type d -exec rm -rf {} + 2>/dev/null || true
