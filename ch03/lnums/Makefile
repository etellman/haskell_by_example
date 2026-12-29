.PHONY: test lint check build

build:
	stack build

test:
	stack test

lint:
	hlint app src test

check: lint test
