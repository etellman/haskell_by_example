.PHONY: test lint check

test:
	stack test

lint:
	hlint app src test

check: lint test
