.PHONY: tests test-bb

tests:
	pnpm install --frozen-lockfile
	pnpm exec shadow-cljs -A:dev compile ci-tests
	pnpm exec karma start --single-run
	clojure -A:dev:test:clj-tests -J-Dguardrails.config=guardrails-test.edn -J-Dguardrails.enabled
	bb test-bb

# Babashka smoke check only (needs bb >= the :min-bb-version in bb.edn)
test-bb:
	bb test-bb
