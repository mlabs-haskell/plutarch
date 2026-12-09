.PHONY: goldens

# Run the tests and regenerate golden files
goldens:
	cabal test test:tests --test-options='--accept'
