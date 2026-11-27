# Running tests

From the repository root, `dotnet test` runs the unit tests without the
html5lib tokenizer conformance suite or its fixtures.

To run the html5lib suite, initialize the fixture submodule and opt in:

```shell
git submodule update --init
dotnet test -p:RunHtml5libTests=true --filter "Category=html5lib"
```

Omit the filter to run both suites. Conformance cases for unimplemented
tokenizer behavior may still fail.
