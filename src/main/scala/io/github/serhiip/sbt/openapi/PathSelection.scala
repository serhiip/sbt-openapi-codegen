package io.github.serhiip.sbt.openapi

import io.circe.{Json, JsonObject}

import scala.collection.mutable

object PathSelection {
  def prune(root: Json, filter: PathFilter, overrides: Set[String]): Either[List[String], Json] =
    if filter.isEmpty then Right(root)
    else {
      val paths = root.asObject.flatMap(_("paths")).flatMap(_.asObject).getOrElse(JsonObject.empty)
      val names = paths.keys.toList
      val missed = filter.include.filterNot(regex => names.exists(regex.matches))
      val selected = names.filter(path => selects(filter, path))
      for {
        _    <- Either.cond(missed.isEmpty, (), missed.map(regex => s"include pattern '${regex.pattern.pattern}' matches no path"))
        _    <- Either.cond(selected.nonEmpty, (), List("path filter selects no paths"))
        kept <- {
          val reachable = Walker(componentMap(root), overrides).schemas(selected.flatMap(name => paths(name)))
          val schemas = root.asObject
            .flatMap(_("components"))
            .flatMap(_.asObject)
            .flatMap(_("schemas"))
            .flatMap(_.asObject)
            .getOrElse(JsonObject.empty)
          val matching = schemas.filter((name, _) => reachable.contains(name))
          Either.cond(matching.nonEmpty, matching, List("path filter selects no schemas"))
        }
      } yield replaceSchemas(root, kept)
    }

  private def selects(filter: PathFilter, path: String): Boolean = {
    val included = filter.include.isEmpty || filter.include.exists(_.matches(path))
    included && !filter.exclude.exists(_.matches(path))
  }

  private def componentMap(root: Json): Map[String, JsonObject] =
    root.asObject.flatMap(_("components")).flatMap(_.asObject) match {
      case None             => Map.empty
      case Some(components) =>
        components.toIterable.flatMap((kind, value) => value.asObject.map(kind -> _)).toMap
    }

  private def replaceSchemas(root: Json, schemas: JsonObject): Json =
    root.mapObject { obj =>
      val components = obj("components").flatMap(_.asObject).getOrElse(JsonObject.empty)
      obj.add("components", Json.fromJsonObject(components.add("schemas", Json.fromJsonObject(schemas))))
    }

  private final class Walker(components: Map[String, JsonObject], overrides: Set[String]) {
    private val reachable = mutable.LinkedHashSet.empty[String]
    private val seen = mutable.LinkedHashSet.empty[String]

    def schemas(nodes: Iterable[Json]): Set[String] = {
      nodes.foreach(walk)
      reachable.toSet
    }

    private def walk(node: Json): Unit = {
      node.asArray.foreach(_.foreach(walk))
      node.asObject.foreach { obj =>
        obj("$ref").flatMap(_.asString).foreach(follow)
        mappingTargets(obj).foreach(followSchema)
        obj.toIterable.foreach { (key, value) =>
          if key != "$ref" && key != "discriminator" then walk(value)
        }
      }
    }

    private def followSchema(value: String): Unit =
      if value.startsWith("#/") then follow(value)
      else follow("#/components/schemas/" + value)

    private def follow(ref: String): Unit =
      parseRef(ref).foreach { (kind, name) =>
        val key = s"#/components/$kind/$name"
        if !seen.contains(key) then {
          seen += key
          components.get(kind).flatMap(_(name)).foreach { target =>
            if kind == "schemas" then {
              reachable += name
              if !overrides.contains(name) then walk(target)
            } else walk(target)
          }
        }
      }

    private def mappingTargets(obj: JsonObject): Iterable[String] =
      obj("discriminator")
        .flatMap(_.asObject)
        .flatMap(_("mapping"))
        .flatMap(_.asObject)
        .toList
        .flatMap(_.values.flatMap(_.asString))
  }

  private def parseRef(ref: String): Option[(String, String)] = {
    val prefix = "#/components/"
    if !ref.startsWith(prefix) then None
    else {
      val rest = ref.stripPrefix(prefix)
      val slash = rest.indexOf('/')
      if slash <= 0 || slash == rest.length - 1 then None
      else {
        val kind = rest.take(slash)
        val name = rest.drop(slash + 1)
        val nested = name.indexOf('/')
        val component = if nested < 0 then name else name.take(nested)
        Option.unless(component.isEmpty)(kind -> component)
      }
    }
  }
}
