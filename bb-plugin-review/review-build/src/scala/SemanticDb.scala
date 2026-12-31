package reviewbuild

import reviewcore.{Hash, IndexedFile, Occurrence}

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*
import scala.meta.internal.semanticdb.{SymbolInformation, SymbolOccurrence, TextDocument, TextDocuments}
import scala.meta.internal.semanticdb.SymbolInformation.{Kind, Property}

object SemanticDb:
  /** What the compiler wrote under the class folders about sources that are in `root` and still as it read them. */
  def read(root: Path, classFolders: List[Path]): Vector[IndexedFile] =
    val documents = classFolders.distinct.map(_.resolve("META-INF/semanticdb")).filter(Files.isDirectory(_)).flatMap { folder =>
      val walk = Files.walk(folder)
      try walk.iterator.asScala.filter(_.toString.endsWith(".semanticdb")).toList.flatMap(f => TextDocuments.parseFrom(Files.readAllBytes(f)).documents)
      finally walk.close()
    }
    documents
      .filter(d => sourceIsUnchanged(root, d))
      .distinctBy(_.uri)
      .map(indexed)
      .toVector
      .sortBy(_.path)

  private def sourceIsUnchanged(root: Path, document: TextDocument): Boolean =
    val source = root.resolve(document.uri)
    Files.isRegularFile(source) && md5(Files.readAllBytes(source)) == document.md5

  private def md5(bytes: Array[Byte]) =
    java.security.MessageDigest.getInstance("MD5").digest(bytes).map(b => f"$b%02X").mkString

  private def indexed(document: TextDocument): IndexedFile =
    val infos = document.symbols.map(s => s.symbol -> s).toMap
    val occurrences = document.occurrences.toVector.flatMap { o =>
      o.range.filter(r => r.startLine == r.endLine && r.endCharacter > r.startCharacter && o.symbol.nonEmpty).map { r =>
        val local = o.symbol.startsWith("local")
        Occurrence(r.startLine, r.startCharacter, r.endCharacter, if local then "" else o.symbol, o.role == SymbolOccurrence.Role.DEFINITION, kind(o.symbol, infos.get(o.symbol)))
      }
    }
    IndexedFile(document.uri, document.md5, Hash.of(document.uri + document.md5 + occurrences.mkString), occurrences)

  /** The compiler describes a file's own symbols; another's kind is read from how its symbol is written. */
  private def kind(symbol: String, info: Option[SymbolInformation]): String =
    def has(property: Property) = info.exists(i => (i.properties & property.value) != 0)
    if symbol.endsWith("/") then "k"
    else if has(Property.VAR) then "w"
    else
      info.map(_.kind) match
        case Some(Kind.CLASS | Kind.TRAIT | Kind.INTERFACE)     => "t"
        case Some(Kind.TYPE | Kind.TYPE_PARAMETER)              => "p"
        case Some(Kind.OBJECT | Kind.PACKAGE_OBJECT)            => "o"
        case Some(Kind.PARAMETER | Kind.SELF_PARAMETER)         => "a"
        case Some(Kind.LOCAL)                                   => "l"
        case Some(Kind.FIELD)                                   => "v"
        case _ if has(Property.VAL)                             => "v"
        case Some(Kind.METHOD | Kind.CONSTRUCTOR | Kind.MACRO)  => "m"
        case _ if symbol.startsWith("local")                    => "l"
        case _ if symbol.endsWith("#")                          => "t"
        case _ if symbol.endsWith("]")                          => "p"
        case _ if symbol.endsWith(").")                         => "m"
        case _ if symbol.endsWith(")")                          => "a"
        case _ if symbol.contains("#")                          => "v"
        case _                                                  => "o"
