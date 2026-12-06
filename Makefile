RACO ?= raco

.PHONY: test
test:
	$(RACO) test peg-tests/*.rkt
