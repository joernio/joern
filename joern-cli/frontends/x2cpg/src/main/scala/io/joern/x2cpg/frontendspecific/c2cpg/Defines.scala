package io.joern.x2cpg.frontendspecific.c2cpg

object Defines {

  // Name of the tag c2cpg gives the TYPE_DECL of a C++ class for each of its virtual bases, which all paths to that base
  // share as one subobject (`struct D : virtual B`). Its value is the base's full name as it appears in the TYPE_DECL's
  // INHERITS_FROM_TYPE_FULL_NAME.
  val VirtualBaseTag = "VIRTUAL_BASE"

  // Name of the tag c2cpg gives a C++ virtual call whose name lookup, which CDT does, finds a member function of another
  // class than the receiver's (`struct D : A {}; d->f()` finds `A::f`). Its value is the call's full name with that
  // class in place of the receiver's (`A.f:int()`).
  val CalledDeclarationTag = "CALLED_DECLARATION"

  // Name of the tag c2cpg gives the METHOD of a C++ member function for each member function CDT finds it overrides
  // ([class.virtual]/2). Its value is that method's full name (`A.copy:A*()` for `B *B::copy()`).
  val OverriddenMethodTag = "OVERRIDES"

  // Name of the tag c2cpg gives the METHOD of a C++ member function whose overridden member functions CDT cannot find:
  // its binding or a base of its class does not resolve, or its class is a template. Its value is empty.
  val OverridesUnknownTag = "OVERRIDES_UNKNOWN"

  // Name of the tag c2cpg gives a C++ virtual call through `this` in a constructor or destructor, where the object's
  // dynamic type is the constructor's or destructor's class ([class.cdtor]/4). Its value is that class's full name.
  val DynamicTypeTag = "DYNAMIC_TYPE"

}
