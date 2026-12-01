package io.github.serhiip.sbt.openapi

import java.io.File
import scala.concurrent.duration.*
import scala.util.matching.Regex

enum OpenApiSource:
  case FromFile(file: File)
  case FromUrl(url: String, ttl: FiniteDuration = 24.hours)

enum FieldNaming:
  case AsInSpec
  case CamelCase

final case class PathFilter(include: List[Regex] = Nil, exclude: List[Regex] = Nil):
  def isEmpty: Boolean = include.isEmpty && exclude.isEmpty

final case class GeneratorOptions(
    definitionsPerFile: Int = 40,
    explicitCodecFieldThreshold: Int = 64,
    codecChunkSize: Int = 20,
    discriminatorTagHints: List[String] = List("type", "role", "kind", "status"),
    generateExampleTests: Boolean = true,
    fieldNaming: FieldNaming = FieldNaming.CamelCase
)

final case class OpenApiSpec(
    name: String,
    source: OpenApiSource,
    packageName: String,
    typeOverrides: Map[String, String] = Map.empty,
    exampleExclusions: Set[String] = Set.empty,
    options: GeneratorOptions = GeneratorOptions(),
    pathFilter: PathFilter = PathFilter()
)
