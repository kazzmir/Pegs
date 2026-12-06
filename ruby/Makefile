.PHONY: all test clean

all:
	raco make main.rkt lang/reader.ss run.rkt

test: all
	cd .. && sh ruby/tests/run/check.sh

clean:
	rm -rf compiled lang/compiled
