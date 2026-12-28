# 1.4.1 (unreleased)

* Fixed: since 1.4.0, `com.fulcrologic.guardrails.core` (and therefore `com.fulcrologic.guardrails.malli.core`)
  failed to load in babashka ("Unable to resolve symbol: clojure.core/-reset-methods"). The library loads in
  babashka again, and `>defn` and friends are checked there (spec and Malli flavors).
* In babashka, `>defprotocol` defines a plain, unchecked protocol (plus `::Proto`). When guardrails is enabled, a
  one-time notice says that protocol calls are not checked in babashka (suppressed by `guardrails.silent`).
  JVM Clojure and ClojureScript behavior is unchanged.
* Added a babashka smoke check (`bb test-bb`), run by `make tests` and in CI. Minimum tested babashka: 1.13.231.

# 1.4.0

* Added `>defprotocol` (spec and Malli flavors, plus a `noop` version): a `defprotocol` whose methods are declared
  with gspecs. Method calls are checked like `>defn` calls for every kind of implementation, the methods are mockable
  (with `with-redefs`, `when-mocking!`, `provided!`) with mock validation, and `::Proto` is defined as a "satisfies the
  protocol" spec/schema. Includes a clj-kondo hook.

# 1.2.5

* Removed async support (new optimizations are better)

# 1.2.1 - 1.2.4

* Minor bug fixes and optimizations

# 1.2.0-2 Malli Support and Output Improvements

Guardrails now implements all of clojure.spec, Orchestra and Malli’s combined function call validation functionality,
including a number of unique features and a minimal, adjustable runtime performance impact during development. 

In this release:

Malli Support

* Full support for Malli schemas (on par with clojure.spec)
* Substantial performance improvements 
  * runtime check throttling 
  * granular namespace/function exclusions for internal application and library code
  * library authors can declare exclusions for their own non-public-facing namespaces
* Full support for checking such-that predicates on the return value
* Automatic Malli (m/=>) function schema generation for use with native or third-party tooling

Improved output support for schema failures
    
    * Stack pruning/elision
    * Trace tracking
    * Able to select stderr
    * Better config reporting on startup
    * Compact reporting option
    * Added validator memoization for malli


    Non-exhaustive malli checks, various fixes, documentation, code clean-up and reformatting

# 1.2.0 Malli Support, but use 1.2.0-2 instead.

# 1.1.0

* Async reporting
