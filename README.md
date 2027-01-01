# hive-shape-crystal

<!-- hive-badges -->

[![Clojars Project](https://img.shields.io/clojars/v/io.github.hive-agi/hive-shape-crystal.svg)](https://clojars.org/io.github.hive-agi/hive-shape-crystal)
[![cljdoc](https://cljdoc.org/badge/io.github.hive-agi/hive-shape-crystal)](https://cljdoc.org/d/io.github.hive-agi/hive-shape-crystal/CURRENT)
[![CI](https://github.com/hive-agi/hive-shape-crystal/actions/workflows/staging-gate.yml/badge.svg)](https://github.com/hive-agi/hive-shape-crystal/actions/workflows/staging-gate.yml)
[![License: MIT + No Capture License 1.1](https://img.shields.io/badge/License-MITNC--1.1-blue.svg)](https://github.com/the-shop/mitnc/blob/v1.1/LICENSE)

<!-- /hive-badges -->

A source-available [Crystal](https://crystal-lang.org) language tier for
[hive-shape-contracts](https://github.com/hive-agi/hive-spi/tree/main/shape-contracts).
It lets a Clojure host read Crystal source as EDN, address declarations, and
ask for edits, an index, references, and compiler checks. A small helper uses
Crystal's own parser; the descriptor is just data and loads no entry points.

## Install

Install [Crystal 1.22.3](https://github.com/crystal-lang/crystal/releases/tag/1.22.3)
and make sure `crystal --version` works. The JVM code resolves the executable
from the host's `[:formatters :crystal :binary]` setting, then
`HIVE_SHAPE_CRYSTAL`, then a registered toolchain deriver, then `PATH`.
Use a JDK and the [Clojure CLI](https://clojure.org/guides/install_clojure);
CI uses JDK 25. In a tools.deps project, add the Clojars coordinate:

```clojure
{:deps {io.github.hive-agi/hive-shape-crystal {:mvn/version "0.1.1"}}}
```

To use a checkout instead, start `clojure` from its root or put
`{:local/root "../hive-shape-crystal"}` in place of `:mvn/version` in a
neighboring project. The helper is compiled on first use and cached under
`$XDG_CACHE_HOME/hive-shape-crystal`, or `~/.cache/hive-shape-crystal` if the
variable is unset. Listing the descriptor or checking addon health does not
compile the helper.

## Example: locate a declaration

In the Clojure REPL, resolve the descriptor's parse entry and take just the
fields a host needs to show a declaration's location:

```clojure
(require '[hive-shape-crystal.descriptor :as crystal])

(let [parse (requiring-resolve (:parse crystal/descriptor))
      source "# Adds one.\ndef bump(n : Int32) : Int32\n  n + 1\nend\n"
      file (parse source)]
  (mapv #(select-keys % [:name :line :end-line]) (:decls file)))
;; => [{:name "bump", :line 2, :end-line 4}]
```

Lines are one-based; a doc comment does not start the declaration. AST name
coordinates use one-based UTF-16 columns with an exclusive end column.

## Mount in a hive-addon host

Put this library on the host's classpath alongside hive-addon (tested with
1.1.18) and hive-shape-contracts. Let the host discover the manifests under
`META-INF/hive-addons`. The Crystal manifest requests `:shape/lang-tiers`, so
the host mounts the contracts registry before `hive.shape.crystal`. After
mounting, `(hive-shape.lang.registry/tier-for-path "src/example.cr")` returns
the Crystal descriptor. No addon dependency is needed for direct use as in the
example above.

## Descriptor entries

| Entry | What it does |
| --- | --- |
| `:language`, `:extensions`, `:comment`, `:formatter` | Identify Crystal and `.cr` files, describe `#` comments, and name Crystal as the formatter oracle. |
| `:parse`, `:validate` | Read source into a file value with declarations; test whether a value is a tier node. |
| `:render :file`, `:render :node` | Turn a file value or an individual node back into source. |
| `:extent` | Find a declaration's line range from its first line. |
| `:edit :replace-decl`, `:edit :replace-decl-with`, `:edit :insert-decl-after`, `:edit :delete-decl` | Replace with text or a node, insert text, or delete a declaration; return edited source without writing files. |
| `:verify` | Check a source string against the tier's verification gate. |
| `:imports` | Apply additions or removals of `require` paths. |
| `:index` | Report module declarations and relations. |
| `:refs` | Report definition and use sites for a declaration ID. |
| `:check` | Run the Crystal checks for a module and report each gate. |
| `:pattern` | Read a Crystal pattern with holes for structural matching. |
| `:evidence :contract`, `:evidence :lower` | Express supported declaration signatures as data and lower eligible bodies for verification. |

## Addresses

An index node's `:id` is its `:module`, a slash, and its `:name`, and `:refs`
takes that `:id`. The module is the file path from the root, with dots. The
name carries the enclosing types, so methods of different types stay apart:

| Declaration | Address |
| --- | --- |
| instance method `run` of `App::Job` in `src/job.cr` | `src.job/App::Job#run` |
| class method or macro `build` of `App::Job` | `src.job/App::Job.build` |
| type or constant | `src.job/App::Job`, `src.job/App::Job::LIMIT` |
| second overload, or second opening of a type, in the same file | `src.job/App::Job#run~2` |

The number follows source order, so inserting an overload above another one
renumbers it. In 0.1.0 `:name` was the bare method name, which gave
`A#author` and `B#author` of one file the same module and name; a host that
stores nodes by module and name should index again.

`module A::B::C` also defines `A` and `A::B` when nothing else does. Names are
resolved through such modules, but they have no declaration and no node.

## Limits

The tier is experimental. It reads syntax; it does not infer types.

**`:check` runs code from the module.** The build gate expands macros, which
can run commands at compile time, and the spec gate compiles and runs the
specs. Use `:check` only on modules you trust. `:skip-tests? true` skips the
spec gate, not the build gate. `:check` never runs `shards install`: when
`shard.yml` has dependencies and `lib/` is missing, the build gate reports a
failure that says so. Crystal does not type-check a method that nothing calls,
so a green check of a library covers what its build roots and specs reach. A
gate that had nothing to run is marked `:skipped? true`.

**Parsing.** Parsing tells you what the source says, not whether it compiles.
Definitions inside a macro `{% if %}` body are not addressable or indexed, and
declarations that a macro generates are not expanded. A file that starts with
a byte order mark is refused as a syntax error. Source whose syntax tree is
nested more than 160 levels deep is refused as `:crystal/ast-depth`; the
deepest file in the corpora below has 68.

**Edits.** Edits return text; the caller decides whether and where to write it.
Source that `crystal tool format` would change, CRLF source included, is refused
as `:input-not-formatted`. An edit that would change text outside its own
region is refused as `:non-local-format`. For structural matching and rewriting
use `hive-shape-crystal.rewrite/match-pattern` and `rewrite-node`; generic
unification over the raw AST is not safe with heredocs or repeated holes.

**References.** `:refs` is not a list to rename without looking. Each site has a
confidence: a method called on a receiver of unknown type is a 0.25 candidate,
a use in a file that no indexed file loads together with the definition is 0.5,
and one of several matching overloads is 0.55. Review every site at 0.6 or
below. Uses that cannot be renamed by replacing text are listed in
`:indirect-sites`: `a[0]` for `def []`, `super`, names written in macro text,
the `forward?` and `:forward` forms of an enum member `Forward`, and written
occurrences of the name that could not be attributed. Macro text
is split by the compiler at interpolation boundaries. Every whole-name match
in literal chunks is disclosed, including in strings and comments: the index
cannot reliably distinguish emitted code from text in those chunks. `:errors`
counts them and names overriding methods and accessors that share a field; if
it is not empty, a rename needs more than the listed sites. Names that a macro
builds by interpolation cannot be found, nor can overloads defined outside the
indexed root. When several files define the same constant, a use belongs to a
definition that some entry point loads together with it; the index prefers one
in the application over one in `spec/`, and `:refs` still lists the others. A
type that is renamed also prints its new name at run time. Each call analyzes
the whole root.

**Evidence.** Evidence applies only to signatures and bodies the verification
kernel can represent, which is a small part of ordinary Crystal: 30 of 15,679
definitions in the corpora below.

### Measurements

Measured with Crystal 1.22.3 on one development machine, warm JVM. The times
are from 0.1.0; the counts are from 0.1.1:

| Corpus | Files | Index nodes | Index edges | File errors | Index time |
| --- | ---: | ---: | ---: | ---: | ---: |
| Invidious `src` (1ee5530) | 126 | 1,742 | 6,646 | 0 | 4.6 s |
| Crystal standard library `src` | 2,200 | 62,539 | 210,855 | 0 | 61.6 s |

In the Invidious corpus, replacing each of 1,675 declarations with itself
returned the same bytes. Deleting each one passed `:verify` 1,651 times and was
refused as `:non-local-format` 24 times. In a random sample of 60 call edges,
taken before the last overload corrections, 59 were correct; the wrong one was
an overload candidate at 0.55. All 40 sampled edges of other kinds were correct.

## License

Source-available under the MIT + No Capture License 1.1
(`LicenseRef-MITNC-1.1`); see [LICENSE](LICENSE).
