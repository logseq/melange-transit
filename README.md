# melange-transit

Transit JSON reader and writer for native OCaml, js_of_ocaml, and Melange.

The js_of_ocaml and Melange backends wrap the
[cognitect/transit-js](https://github.com/cognitect/transit-js) JSON reader and
writer. The native OCaml backend implements the same Transit JSON behavior in
OCaml. MessagePack is intentionally out of scope because `transit-js` does not
support MessagePack encoding.

The `Transit.Json.value` constructors mirror the transit-js runtime kinds that
can be represented consistently: `Binary` maps to transit-js binary values, and
`Date` maps to JavaScript `Date` values stored as milliseconds since the Unix
epoch. Transit char and quote ground values are exposed as their underlying
values because the transit-js reader unwraps them.

## Usage

Use the platform library that matches your target:

- `melange-transit-core` for shared Transit JSON types and helpers
- `melange-transit-native` for native OCaml
- `melange-transit-jsoo` for js_of_ocaml
- `melange-transit-melange` for Melange

The platform backends depend on `melange-transit-core` and expose the same
`Transit.Json` value API under their wrapped library module:

```ocaml
module Json = Transit_native.Transit.Json

let payload =
  Json.Map
    [
      (Json.Keyword "name", Json.String "Ada");
      (Json.Keyword "roles", Json.Array [ Json.String "admin" ]);
    ]

let json = Json.to_string payload
let decoded = Json.of_string json
```

Normal JSON mode uses `transit.writer("json")`. Verbose mode uses
`transit.writer("json-verbose")`:

```ocaml
let json = Json.to_string ~mode:Json.Verbose payload
```

`transit-js` runtime semantics are preserved. For example, top-level scalar
values are quote-wrapped by the writer, duplicate map keys follow JavaScript Map
semantics, and `json-verbose` date values are written as ISO timestamps.

## Development

This repository uses the fixed Logseq OCaml toolchain below. Do not upgrade
these tools independently. Any toolchain change requires explicit coordinated
approval across the Logseq OCaml repositories, then refresh `toolchain.env`,
CI, any lockfiles, docs and caches together and rerun the build and test suite.

- OCaml compiler 5.5.2
- opam CLI 2.6.1
- Dune 3.24.2
- Melange 7.0.1-55
- js_of_ocaml 6.5.0
- js_of_ocaml-compiler 6.5.0

This repository does not use `js_of_ocaml-ppx`, `dune-build-info` or
`dune-configurator`. It has no checked-in opam lockfile or OCaml CI lane, so
`toolchain.env` and `scripts/check-toolchain.sh` are the local drift guard.

Install opam CLI 2.6.1, then create a fresh local switch and pin the build tools
before installing dependencies:

```sh
opam switch create . --no-install --yes --packages=ocaml-base-compiler.5.5.2,dune.3.24.2,melange.7.0.1-55,js_of_ocaml.6.5.0,js_of_ocaml-compiler.6.5.0
eval "$(opam env)"
opam install . --deps-only --with-test --yes
npm ci
./scripts/check-toolchain.sh
```

If the exact `melange-edn` dependencies are not published in the configured
opam repository, install them from a matching pinned `melange-edn` checkout in
the same switch before running the dependency command.

The switch creation pins every build tool with `--no-install`, so local packages
cannot auto-install against floating tools. If dependency solving proposes
changing any pinned tool, stop instead of upgrading and adjust the coordinated
toolchain first. Node.js and the locked `transit-js`
package are required for the JavaScript backends. Build and run all tests:

```sh
dune build @runtest @test/cross-runtest -j2
```

`@runtest` runs the fixed and QCheck-generated cases for each backend.
`@test/cross-runtest` diffs the encoded output across native, js_of_ocaml, and
Melange.
