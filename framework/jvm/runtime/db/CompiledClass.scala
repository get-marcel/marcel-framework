package marcel.runtime.db

import java.lang.classfile.ClassFile.*
import java.lang.classfile.attribute.{SourceDebugExtensionAttribute, SourceFileAttribute}
import java.lang.classfile.constantpool.{ClassEntry, Utf8Entry}
import java.lang.classfile.{ClassFile, ClassTransform}
import scala.jdk.CollectionConverters.*

/** A class file without what an edit elsewhere in its source file changes: line numbers and what
  * only compilers and debuggers read. `code` is the rest of it, `references` the internal names of
  * the classes it uses, and `texts` its strings and the names of all it uses.
  */
private[marcel] final case class CompiledClass(
    code: Array[Byte],
    references: Set[String],
    texts: Set[String]
)

private[marcel] object CompiledClass:
  // The attributes that the Scala compiler adds are unknown to the JVM.
  private val files = ClassFile.of(
    AttributesProcessingOption.DROP_UNKNOWN_ATTRIBUTES,
    DebugElementsOption.DROP_DEBUG,
    LineNumbersOption.DROP_LINE_NUMBERS,
    StackMapsOption.DROP_STACK_MAPS,
    DeadCodeOption.KEEP_DEAD_CODE,
    ConstantPoolSharingOption.NEW_POOL
  )

  // Scala 3.9.0 crashes on a match over ClassElement and on a MethodModel.
  private val withoutSource = ClassTransform.dropping(element =>
    element.isInstanceOf[SourceFileAttribute] ||
      element.isInstanceOf[SourceDebugExtensionAttribute]
  )

  /** Throws when `bytes` are no class file. */
  def read(bytes: Array[Byte]): CompiledClass =
    val code = files.transformClass(files.parse(bytes), withoutSource)
    val constants = files.parse(code).constantPool.asScala.toList
    CompiledClass(
      code,
      constants.collect { case used: ClassEntry => used.asInternalName }.toSet,
      constants.collect { case text: Utf8Entry => text.stringValue }.toSet
    )
