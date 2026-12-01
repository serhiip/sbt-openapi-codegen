# sbt-openapi-codegen

sbt plugin that generates Scala 3 sources from OpenAPI 3.0 and 3.1 specifications.

```scala
addSbtPlugin("io.github.serhiip" % "sbt-openapi-codegen" % "0.1.1")
```

`pathFilter` limits generation to matching path templates. Schemas those paths reference are kept, including transitive `$ref`s through operations, parameters, request bodies, responses, and other components. A schema that no selected path reaches is omitted. An empty filter generates the whole spec.

```scala
OpenApiSpec(
  name = "OpenAI",
  source = OpenApiSource.FromUrl("https://..."),
  packageName = "demo.openai",
  pathFilter = PathFilter(include = List("/chat/.*".r, "/models".r), exclude = List(".*/stream".r))
)
```

A pattern must match the whole path. An empty `include` list selects every path, then `exclude` removes matches. A schema used by a selected path is generated even when an excluded path uses it too. Escape `{` and `}` when a pattern should match a path parameter literally.
