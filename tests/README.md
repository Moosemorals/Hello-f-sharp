# Running tests

The tests include the html5lib tokenizer conformance suite, whose fixtures live
in a git submodule. Initialize it once, then run everything from the
repository root:

```shell
git submodule update --init
dotnet test
```

To run only the html5lib suite, or only the unit tests:

```shell
dotnet test --filter "Category=html5lib"
dotnet test --filter "Category!=html5lib"
```

Conformance cases for unimplemented tokenizer behavior are skipped, and a few
supported cases may still fail.
