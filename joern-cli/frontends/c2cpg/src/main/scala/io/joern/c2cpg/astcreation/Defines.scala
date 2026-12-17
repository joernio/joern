package io.joern.c2cpg.astcreation

object Defines {
  val MacroStyleTag: String    = "MACRO_STYLE"
  val BitFieldTag: String      = "BIT_FIELD"
  val AggregateKindTag: String = "AGGREGATE_KIND"
  val CLinkageTag: String      = "C_LINKAGE"
  // Name of the tag a frontend gives the LOCAL of a variable that is declared inside a method but whose storage outlives
  // a call of that method. Its value is the storage class as declared, such as `static`, `extern` or `thread_local` in C
  // and C++.
  val StorageClassTag: String                = "STORAGE_CLASS"
  val Any: String                            = io.joern.x2cpg.Defines.Any
  val UnresolvedNamespace: String            = io.joern.x2cpg.Defines.UnresolvedNamespace
  val Void: String                           = "void"
  val This: String                           = "this"
  val Function: String                       = "std.function"
  val Array: String                          = "std.array"
  val Iterator: String                       = "std.iterator"
  val QualifiedNameSeparator: String         = "::"
  val Auto: String                           = "auto"
  val OperatorPointerCall: String            = "<operator>.pointerCall"
  val OperatorMemberPointerDot: String       = "<operator>.memberPointerAccess"
  val OperatorMemberPointerArrow: String     = "<operator>.indirectMemberPointerAccess"
  val OperatorConstructorInitializer: String = "<operator>.constructorInitializer"
  val OperatorTypeOf: String                 = "<operator>.typeOf"
  val OperatorAlignOf: String                = "<operator>.alignOf"
  val OperatorMax: String                    = "<operator>.max"
  val OperatorMin: String                    = "<operator>.min"
  val OperatorEllipses: String               = "<operator>.op_ellipses"
  val OperatorUnknown: String                = "<operator>.unknown"
  val OperatorNoExcept: String               = "<operator>.noexcept"
  val OperatorCall: String                   = "<operator>()"
  val OperatorNew: String                    = "<operator>.new"
  val OperatorDeleteArray: String            = "<operator>.deleteArray"
  val DuplicateSuffix                        = "<duplicate>"
  val NamespaceExtension                     = "<extension>"
  val ConstSuffix                            = "<const>"
  val GlobalTag                              = "<global>"
  val UnknownTag                             = "<unknown>"
  val ModifierDeleted                        = "DELETED"
  val ModifierDefaulted                      = "DEFAULTED"
  val NoExceptModifier                       = "NOEXCEPT"
}
