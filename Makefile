.PHONY: goldens

# Run the tests and regenerate golden files
goldens:
	cabal test compilation --test-options='--accept'
