# MicroHs

MicroHs (`mhs`) is a compiler for an extended subset of Haskell. It compiles Haskell to combinators, which are then executed by a small runtime system written in C. The compiler is written in MicroHs and can compile itself. All you need to build and run MicroHs is a C compiler.

There are some [slides](https://augustss.github.io/miso-slides/) with a general presentation of MicroHs.

Contents:
* [Language](#language)
* [Compiler](#compiler)
* [Runtime flags](#runtime-flags)
* [Packages](#packages)
* [Implementation](#implementation)
* [Platforms](#platforms)
* [Contributing](#contributing)

---

# Language

The language is an extended subset of [Haskell 2010](https://www.haskell.org/onlinereport/haskell2010/).

Differences from Haskell 2010 and GHC:
* All supported extensions are always enabled. The only exception is `CPP`, which must be turned on with `{-# LANGUAGE CPP #-}` or the `-XCPP` flag. Other `LANGUAGE` pragmas are ignored, so a pragma for an unsupported extension (e.g., `StrictData`), or one that turns something off (e.g., `NoImplicitPrelude`), has no effect.
* Kind variables need an explicit `forall`.
* Data type contexts are not supported.
* `main` in the top module given to `mhs` is the program entry point, whatever the module is called.
* Many things that should be errors (but are mostly harmless) are not reported.
* Source code and text file I/O always use UTF-8.
* `BangPatterns` are parsed, but only have an effect in a top level `let`/`where`.
* `Int8`, `Int16`, and `Int32` arithmetic raises an exception on overflow instead of wrapping. `Int` and `Int64` wrap, as in GHC, unless the runtime is compiled with `-DWANT_OVERFLOW=1`.
* Unboxed tuple and sum syntax is accepted, but nothing is actually unboxed.
* Mutually recursive modules are allowed, the same way as in GHC, using `.hs-boot` files.

## Extensions

The following extensions are supported:
* [AllowAmbiguousTypes](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/ambiguous_types.html#extension-AllowAmbiguousTypes)
* [BangPatterns](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/strict.html#extension-BangPatterns) (see above)
* [BinaryLiterals](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/binary_literals.html#extension-BinaryLiterals)
* [BlockArguments](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/block_arguments.html#extension-BlockArguments)
* [CApiFFI](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/ffi.html#extension-CApiFFI)
* [ConstrainedClassMethods](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/constrained_class_methods.html#extension-ConstrainedClassMethods)
* [ConstraintKinds](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/constraint_kind.html#extension-ConstraintKinds)
* [CPP](https://downloads.haskell.org/ghc/latest/docs/users_guide/phases.html#extension-CPP)
* [DefaultSignatures](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/default_signatures.html#extension-DefaultSignatures)
* [DeriveAnyClass](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/derive_any_class.html#extension-DeriveAnyClass)
* [DeriveDataTypeable](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/deriving_extra.html#extension-DeriveDataTypeable)
* [DeriveGeneric](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/generics.html#extension-DeriveGeneric)
* [DeriveLift](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/deriving_extra.html#extension-DeriveLift)
* [DeriveFoldable](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/deriving_extra.html#extension-DeriveFoldable)
* [DeriveFunctor](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/deriving_extra.html#extension-DeriveFunctor)
* [DeriveTraversable](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/deriving_extra.html#extension-DeriveTraversable)
* [DerivingStrategies](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/deriving_strategies.html#extension-DerivingStrategies)
* [DerivingVia](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/deriving_via.html#extension-DerivingVia)
* [DisambiguateRecordFields](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/disambiguate_record_fields.html#extension-DisambiguateRecordFields)
* [DoAndIfThenElse](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/doandifthenelse.html#extension-DoAndIfThenElse)
* [DuplicateRecordFields](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/duplicate_record_fields.html#extension-DuplicateRecordFields)
* [EmptyCase](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/empty_case.html#extension-EmptyCase)
* [EmptyDataDecls](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/nullary_types.html#extension-EmptyDataDecls)
* [EmptyDataDeriving](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/empty_data_deriving.html#extension-EmptyDataDeriving)
* [ExistentialQuantification](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/existential_quantification.html#extension-ExistentialQuantification)
* [ExplicitForAll](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/explicit_forall.html#extension-ExplicitForAll)
* [ExplicitNamespaces](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/explicit_namespaces.html#extension-ExplicitNamespaces)
* [ExtendedDefaultRules](https://downloads.haskell.org/ghc/latest/docs/users_guide/ghci.html#extension-ExtendedDefaultRules)
* [ExtraCommas](#extra-commas)
* [ExtraInstanceBindings](#extra-instance-bindings)
* [FlexibleContexts](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/flexible_contexts.html#extension-FlexibleContexts)
* [FlexibleInstances](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/instances.html#extension-FlexibleInstances)
* [ForeignFunctionInterface](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/ffi.html#extension-ForeignFunctionInterface)
* [FunctionalDependencies](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/functional_dependencies.html#extension-FunctionalDependencies)
* [GADTs](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/gadt.html#extension-GADTs)
* [GADTSyntax](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/gadt_syntax.html#extension-GADTSyntax)
* [GeneralisedNewtypeDeriving](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/newtype_deriving.html#extension-GeneralisedNewtypeDeriving)
* [HexFloatLiterals](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/hex_float_literals.html#extension-HexFloatLiterals)
* [ImportQualifiedPost](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/import_qualified_post.html#extension-ImportQualifiedPost)
* [ImportShadowing](#import-shadowing)
* [IncoherentInstances](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/instances.html#extension-IncoherentInstances)
* [InstanceSigs](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/instances.html#extension-InstanceSigs)
* [KindSignatures](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/kind_signatures.html#extension-KindSignatures)
* [LambdaCase](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/lambda_case.html#extension-LambdaCase)
* [LiberalTypeSynonyms](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/liberal_type_synonyms.html#extension-LiberalTypeSynonyms)
* [MagicHash](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/magic_hash.html#extension-MagicHash)
* [MonomorphismRestriction](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/monomorphism.html#extension-MonomorphismRestriction)
* [MultiClassInstances](#multi-class-instances)
* [MultilineStrings](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/multiline_strings.html#extension-MultilineStrings)
* [MultiParamTypeClasses](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/multi_param_type_classes.html#extension-MultiParamTypeClasses)
* [MultiWayIf](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/multiway_if.html#extension-MultiWayIf)
* [NamedDefaults](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/named_defaults.html#extension-NamedDefaults)
* [NamedFieldPuns](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/record_puns.html#extension-NamedFieldPuns)
* [NegativeLiterals](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/negative_literals.html#extension-NegativeLiterals)
* [NoDatatypeContexts](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/datatype_contexts.html#extension-DatatypeContexts)
* [NondecreasingIndentation](https://downloads.haskell.org/ghc/latest/docs/users_guide/bugs.html#extension-NondecreasingIndentation)
* [NoStarIsType](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/poly_kinds.html#extension-StarIsType)
* [NumericUnderscores](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/numeric_underscores.html#extension-NumericUnderscores)
* [OrPatterns](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/or_patterns.html#extension-OrPatterns)
* [OverlappingInstances](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/instances.html#extension-OverlappingInstances)
* [OverloadedRecordDot](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/overloaded_record_dot.html#extension-OverloadedRecordDot)
* [OverloadedRecordUpdate](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/overloaded_record_update.html#extension-OverloadedRecordUpdate)
* [OverloadedStrings](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/overloaded_strings.html#extension-OverloadedStrings)
* [PatternSynonyms](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/pattern_synonyms.html#extension-PatternSynonyms)
* [PolyKinds](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/poly_kinds.html#extension-PolyKinds)
* [PolymorphicComponents](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/rank_polymorphism.html#extension-RankNTypes) (an old name for `RankNTypes`)
* [PostfixOperators](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/rebindable_syntax.html#extension-PostfixOperators)
* [QualifiedDo](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/qualified_do.html#extension-QualifiedDo)
* [QualifiedStrings](#qualified-strings)
* [QuantifiedConstraints](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/quantified_constraints.html#extension-QuantifiedConstraints) (only in superclass contexts)
* [RankNTypes](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/rank_polymorphism.html#extension-RankNTypes)
* [RecordWildCards](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/record_wildcards.html#extension-RecordWildCards)
* [RecursiveDo](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/recursive_do.html#extension-RecursiveDo) (without optimal `mdo` desugaring)
* [RequiredTypeArguments](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/required_type_arguments.html#extension-RequiredTypeArguments)
* [ScopedTypeVariables](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/scoped_type_variables.html#extension-ScopedTypeVariables)
* [StandaloneDeriving](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/standalone_deriving.html#extension-StandaloneDeriving)
* [StandaloneKindSignatures](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/poly_kinds.html#extension-StandaloneKindSignatures)
* [StaticPointers](#static-pointers) (with some differences)
* [StringInterpolation](#string-interpolation)
* [TupleSections](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/tuple_sections.html#extension-TupleSections) (only pairs right now)
* [TypeApplications](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/type_applications.html#extension-TypeApplications)
* [TypeLits](#type-level-literals)
* [TypeOperators](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/type_operators.html#extension-TypeOperators)
* [TypeSynonymInstances](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/instances.html#extension-TypeSynonymInstances)
* [UndecidableInstances](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/instances.html#extension-UndecidableInstances)
* [UndecidableSuperClasses](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/undecidable_super_classes.html#extension-UndecidableSuperClasses)
* [UnicodeSyntax](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/unicode_syntax.html#extension-UnicodeSyntax)
* [ViewPatterns](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/view_patterns.html#extension-ViewPatterns)

### Deriving

Deriving is supported for `Bounded`, `Data`, `Enum`, `Eq`, `Foldable`, `Functor`, `Generic`, `Generic1`, `Ix`, `Lift`, `Ord`, `Read`, `Show`, and `Traversable`.

`Typeable` is automatic: every `data` type, `newtype`, and class gets a `Typeable` instance. This needs the class `Data.Typeable.Typeable`, which is known in any module that imports the `Prelude`. To avoid the instance for a `data` type or `newtype`, e.g., in a module that does not import the `Prelude`, add an empty `deriving ()` clause. This turns off all deriving for that type, including the `HasField` instances for its record fields, so any other deriving clauses on the same declaration are ignored. There is no way to avoid the instance for a class.

### Extra commas

A comma separated list can have an extra comma at the beginning or at the end. This makes it easier to add, remove, and reorder items, and to make items conditional with CPP. For example:
```haskell
module M(
    Color(Red, Green,),
    main,
  ) where

data Color = Red | Green
  deriving (
    Eq,
    Show,
  )

colors :: [Color]
colors = [
    Red,
    Green,
  ]
```
A leading or trailing comma is allowed in list literals and list comprehensions, export and import lists (and the lists of constructors and methods in them), deriving and `default` clauses, record declarations, record construction and update, guards, and functional dependencies. Only a trailing comma is allowed in a list of names before `::` and in a fixity declaration, e.g., `x, y, :: Int`. Tuples cannot have extra commas, since that would conflict with tuple sections.

GHC will also get this extension; see the [accepted proposal](https://github.com/ghc-proposals/ghc-proposals/blob/master/proposals/0748-extra-commas.rst).

### Extra instance bindings

An instance declaration can have a second `where` with bindings that are not methods. These bindings can be used in the methods, and they can use the type variables and the context of the instance, but they are not visible outside the instance. This extension is MicroHs only. For example:
```haskell
instance Show a => Show (Tree a) where
    showsPrec _ t = go 0 t
  where
    go :: Int -> Tree a -> ShowS
    go n (Leaf x)   = indent n . shows x . showString "\n"
    go n (Node l r) = indent n . showString "Node\n" . go (n+2) l . go (n+2) r
    indent n = showString (replicate n ' ')
```
The second `where` must be indented less than the methods, so that it ends the block of methods.

### Import shadowing

A top level definition in a module shadows an imported definition with the same name. In Haskell 2010, using such a name is an error, since it is ambiguous. The imported definition can still be used with a qualified name:
```haskell
import Data.List

insert :: Int -> [Int] -> [Int]     -- shadows Data.List.insert
insert x xs = x : xs

test = (insert 1 [2, 3], Data.List.insert 2 [1, 3])
```

### Multi-class instances

An instance declaration can define instances of several classes at once, by giving a tuple of class constraints instead of a single one. The methods of all the classes go in the same `where`, and the instance context applies to all of them. This extension is MicroHs only. For example:
```haskell
data Color = Red | Green

instance (Eq Color, Show Color) where
  Red   == Red   = True
  Green == Green = True
  _     == _     = False
  show Red   = "Red"
  show Green = "Green"

class Describe a where
  describe :: a -> String
  describe _ = "something"

class Name a where
  name :: a -> String
  name _ = "nameless"

instance Show a => (Describe [a], Name [a]) where
  describe xs = "a list of length " ++ show (length xs)
  name = show
```
The classes can also be given by a constraint synonym. An instance declaration without a `where` gives instances where all methods have their default definitions:
```haskell
type Both a = (Describe a, Name a)

instance Both Bool
```

### Qualified strings

A string literal can be qualified with a module name, `M."..."`. This means `M.fromString "..."`, using whatever `fromString` is in scope as `M.fromString`. It gives a lightweight way to have string literals of different types without turning on `OverloadedStrings` for the whole module.

### Static pointers

When `e` is closed, `static e` has type `StaticPtr t` when `e` has type `t`. The compiler moves `e` to a top level definition of its own, and the pointer is identified by the name of that definition, e.g., `M.f$static0` for the first `static` in the definition of `f` in the module `M`. The name only depends on the source, so it can be sent to another instance of the same program (e.g., another JavaScript interpreter running the same code) and be looked up there:
```haskell
import Mhs.StaticPtr

double :: StaticPtr (Int -> Int)
double = static (* 2)

-- staticPtrName double is "M.double$static0", and
-- unsafeLookupStaticPtr "M.double$static0" :: Maybe (StaticPtr (Int -> Int)) is Just double
```
`Mhs.StaticPtr` exports `StaticPtr`, `deRefStaticPtr`, `staticPtrName`, `unsafeLookupStaticPtr :: String -> Maybe (StaticPtr a)` (it does not check the type), and `staticPtrNames`, the names of all the static pointers of the program. The table of static pointers is made when the program is linked, from the modules that the program imports, directly or indirectly. A module from a package is included when the program uses one of its definitions.

The differences from GHC's [StaticPointers](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/static_pointers.html) are:
* `static` is only a keyword when there is no `static` in scope, so programs that define their own `static` still work.
* There is no `Typeable` constraint, so static pointers can be polymorphic, e.g., `static length :: StaticPtr ([a] -> Int)`.
* As in GHC, `e` can use top level definitions and local variables that are bound to closed expressions (the expressions are copied into the static pointer), but not lambda bound variables or the class constraints of the enclosing function.
* There is no `GHC.StaticPtr` (with `StaticKey`, `IsStatic`, and `StaticPtrInfo`). It can be written on top of `Mhs.StaticPtr`, with a fingerprint of the name as the `StaticKey`.
* In interactive mode the table of static pointers is empty.

### String interpolation

A string literal prefixed by `s` can contain interpolated expressions, written `${expr}`:
```haskell
greet :: String -> Int -> String
greet name n = s"Hello ${name}, you are number ${n + 1}"
```
Interpolation also works with multi-line strings, `s"""..."""`, and interpolated strings can be nested.

The string `s"foo ${e} bar"` is translated into
```haskell
interpolateFinalize (interpolateRaw "foo " `interpolateAppend`
                     interpolateValue e    `interpolateAppend`
                     interpolateRaw " bar" `interpolateAppend`
                     interpolateEmpty)
```
The unqualified form uses the definitions in `Data.String.Interpolate`, where `interpolateValue` uses the `Interpolate` class (similar to `Show`, but strings and characters are not quoted) and the result can be any `IsString` type. A qualified form, `M.s"..."`, uses `M.interpolateRaw` etc. instead, so you can provide your own interpretation. `Data.String.Interpolate.Basic` is a simple alternative where all interpolated values must already have the result type.

### Type-level literals

Natural numbers and strings can be used as types, with the kinds `Nat` and `Symbol`. The classes `KnownNat` and `KnownSymbol`, with the methods `natVal` and `symbolVal`, turn them into values. They are all exported from `Data.TypeLits`, which in GHC is called `GHC.TypeLits`. For example:
```haskell
import Data.TypeLits
import Data.Proxy

newtype Vec (n :: Nat) = Vec [Int]

vlen :: forall n . KnownNat n => Vec n -> Integer
vlen _ = natVal (Proxy :: Proxy n)      -- vlen (Vec [] :: Vec 3) is 3
```
In GHC, type-level literals are part of [DataKinds](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/data_kinds.html#extension-DataKinds) (see [type-level literals](https://downloads.haskell.org/ghc/latest/docs/users_guide/exts/type_literals.html)). MicroHs only has the literals; it cannot use data types as kinds, and there are no type-level operations on numbers or strings.

## Records

MicroHs implements the overloaded record extensions. A field `a` of a record `r` can be accessed as `r.a`, as well as with the usual `a r`. The former is overloaded and works for any record type with a field `a`, whereas the latter uses the usual monomorphic field selector. A field update has the usual syntax, `r{ a = e }`, but it is also overloaded, so it can update the field `a` of any record type. The type classes `HasField` and `SetField` capture this: `HasField "name" rec ty` means that the record type `rec` has a field `name` of type `ty`, which can be extracted with `getField`, and `SetField "name" rec ty` means that the field can be set with `setField`.

Record updates can also update nested fields, e.g., `r{ a.b.c = e }`. This does not easily work in GHC, since GHC does not fully implement `OverloadedRecordUpdate`. When GHC decides how to do it, MicroHs will follow suit.

Record updates cannot change the type of polymorphic fields.

To avoid quadratic code generation, `SetField` instances are not generated for records with a constructor that has more than 64 fields. Ordinary record updates on such records still work (when the record type is known) by desugaring directly to a `case` expression, but `setField`, overloaded updates of unknown type, and nested record updates (`r{ a.b = e }`) are not supported for them.

## Libraries

The `Prelude` contains the functions from the Haskell Report and a few extensions. The `base` package contains most of what GHC has in `base`.

To avoid the `Prelude` completely (which is needed in parts of `base` to avoid circular imports), use `import qualified Prelude()`. The compiler then does not even open `Prelude.hs`, and it also skips the automatic qualified import of `Mhs.Builtin`. Note that the `NoImplicitPrelude` pragma has no effect.

### MicroHs specific modules

Besides the usual modules, `base` has some modules that are specific to MicroHs:
* `Data.String.Interpolate` and `Data.String.Interpolate.Basic`, for [string interpolation](#string-interpolation).
* `Data.TypeLits`, for [type-level literals](#type-level-literals).
* `Mhs.Builtin` exports what the compiler refers to in the code it generates, e.g., in derived instances. It is imported automatically, qualified with a name that cannot be written in a program.
* `Mhs.Engine` runs concurrent MicroHs engines in separate OS threads, communicating by `ByteString` messages, see [below](#concurrent-engines).
* `Mhs.Print` has `cuprint` and `cprint`, which print the combinator graph of a value (see [Debugging](#debugging)).
* `Mhs.IntMap` is a simple map from `Int`s that are not negative, `Mhs.Text.ParserComb` a parser combinator library, and `Mhs.Text.PrettyPrint.HughesPJLite` a pretty printer, with the class `Pretty` in `Mhs.Text.PrettyPrint.HughesPJLiteClass`. The compiler uses them too, see `lib/libmhs`.
* `Mhs.Compile` has `compile :: a -> a`, which compiles a function to machine code at run time (see [Compiling functions to machine code](#compiling-functions-to-machine-code)).
* `Mhs.Reflect` turns a value, or a combinator file, back into lambda expressions. `Mhs.Extract` reads the graph directly (with the primitive `nodeAddr`), and extracts the code of a function, i.e., the partial applications in the graph of its value that make up the function.
* `Mhs.StaticPtr` has the `StaticPtr` type, for [static pointers](#static-pointers).
* `System.Compress` compresses and decompresses strings of bytes, e.g., `compressLZMA` and `decompressLZMA`.
* `System.IO.MD5` computes MD5 checksums of strings, files, and handles.
* `System.IO.Serialize` writes and reads values, see [below](#serialization).
* `System.IO.StringHandle` makes a `Handle` that reads from a string (`stringToHandle`), or collects what is written to a handle in a string (`handleWriteToString`). There are also `ByteString` versions.
* `System.IO.TimeMilli` gives the time in milliseconds or microseconds.
* `System.IO.Transducers` adds a layer to a `Handle` that transforms what is read or written, e.g., compression (`addLZMA`), Base64 encoding (`addBase64`), UTF-8 encoding (`addUTF8`), or buffering (`addBuffer`).
* `System.RTS` gives the number of reductions and allocated cells so far (`getStats`), and runs a garbage collection (`gc`).

### Serialization

`System.IO.Serialize` can write any value to a handle and read it back, even functions and values with sharing or cycles. The exceptions are values that refer to C data, such as `Ptr`, `FunPtr`, and file handles (except `stdin`, `stdout`, and `stderr`), and `MVar`s, `ThreadId`s, and weak pointers. The value is written in the [combinator file format](COMB.md), so it can only be read by a program with the same version of the runtime.

Use `hSerializeDescr` and `hDeserializeDescr` when you can, since they are safer. They need a `Data` instance for the type. `hSerializeDescr` writes a checksum of the complete type (all constructors and the types of their fields, recursively) before the value, and `hDeserializeDescr` returns `Nothing` if it does not match the type that it is expected to read. Functions have a `Data` instance too, and the checksum of a function type includes its argument and result types, so this also works for functions and for data types with function fields:
```haskell
import Data.Data
import System.IO
import System.IO.Serialize

data Shape = Circle Double | Rect Double Double
  deriving (Show, Data)

main :: IO ()
main = do
  withBinaryFile "shapes.ser" WriteMode $ \ h -> hSerializeDescr h [Circle 1, Rect 2 3]
  r <- withBinaryFile "shapes.ser" ReadMode hDeserializeDescr
  print (r :: Maybe [Shape])      -- Just [Circle 1.0,Rect 2.0 3.0]
```
`hSerialize` and `hDeserialize` do no check at all, and reading a value as the wrong type will probably crash the program. Use them only for values whose type has no `Data` instance. There are also `writeSerialized` and `readSerialized`, which work on files, and `writeSerializedCompressed`, which compresses the data (`readSerialized` handles both).

### Concurrent engines

While `Control.Concurrent` runs lightweight Haskell threads cooperatively on one OS thread, `Mhs.Engine` lets a program run several independent MicroHs evaluators in parallel, each in its own OS thread with its own heap, stack, garbage collector, and thread scheduler. Engines share no heap nodes — only `ByteString` messages and `EngineId`s pass between them — so garbage collection in one engine never stops the others.

`Mhs.Engine` exports:
* `EngineId` — an abstract identifier for an engine (`Eq`, `Ord`, `Show`, `Hashable`). IDs increase monotonically and are never reused within a process.
* `EngineParams { heapSize, stackSize, engineArgs }` and `defaultEngineParams` — configuration for a new engine. A `heapSize` or `stackSize` of `0` inherits the creator's setting; an empty `engineArgs` uses the default program name.
* `newEngine :: EngineParams -> IO () -> IO EngineId` — serializes the action with `System.IO.Serialize` and runs it in a new OS thread. `newEngineFromBS` starts an engine directly from already-serialized (or compiled) combinator bytes.
* `sendEngine :: EngineId -> ByteString -> IO ()` and `trySendEngine :: EngineId -> ByteString -> IO Bool` — enqueue a message in the target engine's mailbox without blocking. Message order between a given sender and receiver is preserved. `sendEngine` throws `EngineNotFound` if no live engine has that ID; `trySendEngine` returns `False`.
* `receive :: IO ByteString` and `tryReceive :: IO (Maybe ByteString)` — receive the next message from this engine's mailbox. `receive` blocks only the calling Haskell thread (so `timeout` and `killThread` work as usual), and waiting on the mailbox does not trigger deadlock detection.
* `myEngineId :: IO EngineId` — returns the calling engine's ID.
* `EngineException` — `EnginesUnsupported`, `InvalidEngineParams`, `EngineCreationFailed`, `EngineNotFound`, and `EngineSendFailed`.

For example:
```haskell
import qualified Data.ByteString.Char8 as BS8
import Mhs.Engine

worker :: EngineId -> IO ()
worker parent = do
  msg <- receive
  sendEngine parent (BS8.pack "echo: " <> msg)

main :: IO ()
main = do
  me <- myEngineId
  child <- newEngine defaultEngineParams (worker me)
  sendEngine child (BS8.pack "hello")
  BS8.putStrLn =<< receive        -- echo: hello
```

Some things to keep in mind:
* Because `newEngine` serializes the action, the closure cannot capture non-serializable values (`Ptr`, `FunPtr`, `IORef`, `MVar`, `StablePtr`, or file handles other than `stdin`, `stdout`, and `stderr`). Everything reachable from the action is copied into the new engine.
* A child engine ends when its main action returns, raises an uncaught exception (including `exitWith`), or hits a per-engine runtime error such as `heap exhausted` or `stack overflow`; the other engines keep running. When the initial engine ends, the whole process exits.
* `foreign export` callbacks belong to the initial engine only.
* Concurrent engines require a runtime compiled with `WANT_ENGINES`, which the Unix and Windows configurations enable (turn it off with `-optc -DWANT_ENGINES=0`). Without it, e.g., on emscripten or microcontroller targets, `newEngine` and `sendEngine` throw `EnginesUnsupported`.

### Report compliance

| Module                 | Report compliant          | Comment                                                 |
| ---------------------- | ------------------------: | --------------------------------------------------------|
| Prelude                | yes<sup>[1](#note1)</sup> | missing `catch` (as in GHC)                             |
| Control.Monad          | yes<sup>[1](#note1)</sup> | `fail` not in `Monad` (as in GHC)                       |
| Data.Array             |                       yes |                                                         |
| Data.Bits              |                       yes |                                                         |
| Data.Char              |                        no | missing `lexLitChar`, `readLitChar`                     |
| Data.Complex           | yes<sup>[1](#note1)</sup> | no datatype context                                     |
| Data.Int               |                       yes |                                                         |
| Data.Ix                |                       yes |                                                         |
| Data.List              |                       yes |                                                         |
| Data.Maybe             |                       yes |                                                         |
| Data.Ratio             |                       yes |                                                         |
| Data.Word              |                       yes |                                                         |
| Foreign                |                       yes |                                                         |
| Foreign.C              |                       yes |                                                         |
| Foreign.C.Error        |                       yes |                                                         |
| Foreign.C.String       |                        no | missing functions (in particular `CWString` related)    |
| Foreign.C.Types        |                        no | missing/wrong instances                                 |
| Foreign.ForeignPtr     |                        no | missing `FinalizerEnvPtr`, `newForeignPtrEnv`, `addForeignPtrFinalizerEnv`, `finalizeForeignPtr`, `unsafeForeignPtrToPtr` |
| Foreign.Marshal        |                       yes |                                                         |
| Foreign.Marshal.Alloc  |                       yes |                                                         |
| Foreign.Marshal.Array  |                       yes |                                                         |
| Foreign.Marshal.Error  | yes<sup>[1](#note1)</sup> | `void :: Functor f => f a -> f ()`                      |
| Foreign.Marshal.Utils  |                       yes |                                                         |
| Foreign.Ptr            |                       yes | `freeHaskellFunPtr` does nothing                        |
| Foreign.StablePtr      |                       yes |                                                         |
| Foreign.Storable       |                       yes |                                                         |
| Numeric                |                       yes |                                                         |
| System.Environment     |                       yes |                                                         |
| System.Exit            |                       yes |                                                         |
| System.IO              |                        no | some missing functions and types                        |
| System.IO.Error        | yes<sup>[1](#note1)</sup> | renamed `catch`, `try` to `catchIOError`, `tryIOError` (as in GHC) |

<a name="note1">1.</a> not quite, but close enough, see comment

## FFI

MicroHs supports `foreign import ccall`, `foreign import capi`, `foreign export ccall`, `foreign import javascript`, and `foreign export javascript` (the last two for the emscripten target, see [JavaScript](#javascript)). When running a program directly (using `-r`), in the interactive system, or when generating a `.comb` file, only the C functions built into the runtime (plus those from embedded packages) can be called. When generating a `.c` file or an executable, any C function can be called.

As in GHC, the import string can name header files and use `&` to import the address of a C object. In addition, MicroHs has a non-standard form, `"value EXPR"`, which imports the value of an arbitrary C expression. Inside `EXPR`, `$1`, `$2`, … (up to `$9`) are replaced by the function's arguments, numbered from 1 as in a JavaScript import (and as in GHC); any other `$k`, in particular `$0`, is an error. For example:
```haskell
foreign import capi "value EINTR" eINTR :: Errno
foreign import ccall "value ($1 + $2) * 2" addTwice :: CInt -> CInt -> IO CInt
```
The expression is pasted verbatim into the generated C code, so it must be a valid C expression for the argument and result types. A type without `IO` gives a pure value.

As in GHC, `foreign import ccall "dynamic"` turns a pointer to a C function into a Haskell function; its type must be `FunPtr ft -> ft`. For example:
```haskell
foreign import ccall "dynamic" callIntFun :: FunPtr (CInt -> IO CInt) -> CInt -> IO CInt
```
Like other imports of C functions, it needs a `.c` file or an executable. A call through a pointer has no C prototype to convert the arguments and the result, so the types must match the C function exactly. The types from `Foreign.C.Types`, `Int8` to `Int64`, `Word8` to `Word64`, `Float`, `Double`, `Ptr`, and `FunPtr` (and newtypes of them) are passed as the corresponding C types; `Int` and `Word` are `intptr_t` and `uintptr_t`.

All Haskell threads run on one OS thread, so nothing else runs until a C function that is called on that thread returns. As in the Haskell report, an import of a C function is `safe` unless it is marked `unsafe` (`interruptible` means the same as `safe` here). For a safe import, when another Haskell thread could run in the meantime, the runtime makes the call on another OS thread, and the calling Haskell thread waits for it as for any other blocking operation. For example:
```haskell
foreign import ccall        "unistd.h sleep"  sleep  :: CUInt -> IO CUInt
foreign import ccall unsafe "unistd.h getpid" getpid :: IO CInt
```
Handing a call to another OS thread costs a few microseconds, so mark an import `unsafe` when the C function is quick and cannot block; the imports of the libraries are. An `unsafe` import is always called on the OS thread that runs Haskell, and so is the C code of a `"value EXPR"` import. Some things to know about calls that are made on another OS thread:
* The C function runs at the same time as the Haskell program and as other such calls, and on a different OS thread each time, so it must be thread-safe and must not depend on thread-local state.
* It may call back into Haskell (`foreign export ccall` functions, `apply_sp`, `hs_perform_gc`, and `hs_free_stable_ptr`). A callback from another OS thread runs as its own Haskell thread on the evaluator, so it can freely block on `MVar`s or `threadDelay`, fork threads, and make nested `safe` foreign calls. A callback from an `unsafe` import runs directly on the evaluator's OS thread and must not block.
* An exception thrown to the calling thread (e.g., by `killThread` or `timeout`) is not delivered until the C function has returned.
* `errno` is preserved across both foreign calls and callbacks.
* The OS threads come from a pool. A new one is started when a call finds none idle, without any limit, and a thread that finds nothing to do ends when 4 others are idle already. Each has a 1 MB stack. Change this by compiling the runtime with `-DTHREAD_MAX_IDLE=N` or `-DTHREAD_STACK_SIZE=N`.

This needs a runtime that is compiled with `WANT_THREADS`, which the Unix and Windows configurations turn on (turn it off with `-optc -DWANT_THREADS=0`). Without it, e.g., with emscripten, a safe import is called as an `unsafe` one. The same goes for runtime-internal C functions without a header, and for a program that is run with `-r`.

Some of the FFI is still missing compared to GHC. In particular, `foreign import ccall "wrapper"` is not implemented.

### Calling Haskell from C

A function exported with `foreign export ccall` can be called from C. Compile the module with `-c`, which leaves out the C `main` of the runtime, so the module does not need a `main` either. `mhs` also writes the header file `M_stub.h` (for module `M`, next to the output file) with prototypes for `mhs_init` and the exported functions. The C code must call `mhs_init()` once, before it calls any exported function. For example, with
```haskell
module ForExp where

foreign export ccall funcName :: Int -> IO Int
foreign export ccall "other" (*) :: Int -> Int -> Int    -- exported as other

funcName :: Int -> IO Int
funcName x = do
  putStrLn "funcName called"
  pure (x + 1)
```
and the C program `main.c`
```c
#include <stdio.h>
#include "ForExp_stub.h"

int main(void) {
  mhs_init();
  printf("%d %d\n", (int)funcName(5), (int)other(6, 7));
  return 0;
}
```
the Haskell code can be made into a shared library:
```
mhs -c -optc --shared -optc -fPIC ForExp -olibforexp.so
cc main.c -L. -lforexp -o main
```
On Linux, also add `-Wl,-rpath,'$ORIGIN'` to the `cc` command (or set `LD_LIBRARY_PATH`), so that the library is found when the program runs.

Alternatively, `mhs -c ForExp -oForExpHs.c` writes the C code for the Haskell part. Compile it together with the runtime, `src/runtime/eval.c`, and the C program, with the directories `src/runtime` and `src/runtime/unix` (or another platform) as include directories.

### JavaScript

With the emscripten targets (`-temscripten`, `-tbrowser`, ...) Haskell code can call JavaScript,
hold JavaScript values, and be called back from JavaScript.
The module `GHC.Wasm.Prim` follows GHC's WebAssembly backend, so code written for it needs few changes.
See `tests/JSVal.hs` and `tests/JSCallback.hs` for examples.

#### Calling JavaScript
```Haskell
foreign import javascript [unsafe|safe|interruptible] "code" name :: type
```
The string is JavaScript code, with the arguments as `$1`, `$2`, etc.
It can be an expression, or statements that use `return`:
```Haskell
foreign import javascript unsafe "$1 + $2"                            add     :: Int -> Int -> Int
foreign import javascript unsafe "return document.getElementById($1)" getElem :: JSString -> IO JSVal
foreign import javascript "return (await fetch($1)).status"             status  :: JSString -> IO Int
```
* The code becomes an emscripten `EM_JS` function in the output, so it is ordinary JavaScript
  that emscripten's optimizer sees; nothing is compiled at run time.
* It is statements if, outside brackets, strings and comments, it contains a `;` or the word `return`,
  or starts with a statement keyword (`if`, `let`, `throw`, ...); otherwise it is an expression.
* A `$k` that is not an argument is a compile time error; the arguments start at `$1`, not `$0`.
* The code can use the emscripten `Module` object (e.g., `Module.UTF8ToString($1)`) and `mhsjs`,
  the table of `JSVal`s.

The allowed argument and result types are `Int`, `Word`, `Char`, `Bool`, `Double`, `Float`, `Ptr`, `JSVal`,
newtypes of these (e.g., `JSString`), and `()` as a result.
There is no automatic conversion of `String`, `Text`, lists, or 64 bit integers;
strings go through `toJSString`/`textToJSString` (see below).

As in GHC's WebAssembly backend, the safety annotation selects whether the import is synchronous or asynchronous:

| annotation | the code is | while it runs | a JavaScript exception |
|---|---|---|---|
| `unsafe` | a function | the whole runtime waits | is fatal (use a JavaScript `catch`) |
| `safe`, `interruptible`, or none | an `async` function, so it can use `await` | only the calling thread waits for its Promise; the other threads keep running | is raised as a `JSException`; so is a rejected Promise |

An import without a safety annotation is `safe`, as in the Haskell report, so it is asynchronous.
* A synchronous import is cheaper, and the JavaScript code can call back into Haskell (see below).
  Use `unsafe` for code that does not wait for anything.
* An asynchronous import must return `IO`; only an `unsafe` import can be a pure function.
* The code of an asynchronous import returns a Promise of its value, so an import that should return a
  Promise itself (as a `JSVal`, e.g., to `await` it later) must be `unsafe`.

#### JavaScript values
A `JSVal` is a reference to a JavaScript value, which is kept in a table on the JavaScript side
until the `JSVal` is garbage collected, or `freeJSVal` is called.
`GHC.Wasm.Prim` exports:
```Haskell
JSVal, JSString(..), JSException(..)
toJSString, fromJSString            -- String
textToJSString, textFromJSString    -- Text
freeJSVal
jsNull, jsUndefined, isNull, isUndefined
syncCallback,  syncCallback1,  syncCallback2,  syncCallback3     -- IO ()
syncCallback', syncCallback1', syncCallback2', syncCallback3'    -- IO JSVal, the callback returns a value
asyncCallback, asyncCallback1, asyncCallback2, asyncCallback3
```
The string conversions go through UTF-8 with explicit lengths, so a NUL character and a leading U+FEFF survive.
`JSString` has no `Eq`/`Show` instances, like GHC's.

#### Callbacks: calling Haskell from JavaScript
A Haskell function of type `JSVal -> ... -> IO ()` (or `IO JSVal`) can be turned into a JavaScript function
with `syncCallback`/`asyncCallback` above, or with a `"wrapper"` import:
```Haskell
foreign import javascript "wrapper sync" mkHandler :: (JSVal -> IO ()) -> IO JSVal
```
* `"wrapper sync"` makes a JavaScript function that runs the Haskell code when called and returns when it is done.
* `"wrapper"` makes one that runs the Haskell code later, from the event loop, and returns a `Promise`.

A callback runs as a Haskell thread of its own (so `catch`, `forkIO`, `putMVar`, etc. work),
first and without preemption.
* Called from the JavaScript event loop it may block (e.g., in `takeMVar` or an asynchronous import):
  it then waits like any other thread, and its JavaScript caller gets `undefined`
  (or, for `"wrapper"`, an already resolved Promise).
* A callback that returns a value, one called from the JavaScript code of an import (a Haskell thread
  is then on the C stack), and a `foreign export` called from JavaScript must not block; that is a fatal error.
  So they can only use `unsafe` imports.
* An uncaught Haskell exception in a callback is thrown to the JavaScript caller as an `Error`
  (an asynchronous callback rejects its Promise).
* A callback is released when its `JSVal` is garbage collected or freed with `freeJSVal`.
* A callback that returns a `JSVal` it has already freed gives its JavaScript caller an error; the runtime goes on.

`foreign export javascript` makes a Haskell function callable from JavaScript, where its name gets a `_` prefix, as usual with emscripten. Such a function can also have `Bool` arguments and results, which become 0 and 1. As for C, compile the module with `-c`, and call `_mhs_init()` before any exported function. The `testforexpjs` target in `tests/Makefile` shows how to compile such a module with `emcc` and call it from JavaScript.

#### The program and the event loop
Haskell threads keep their state in the heap, so no C stack has to be preserved and emscripten's ASYNCIFY is not needed.
* Whenever all Haskell threads are blocked (`main` included) the runtime returns to the JavaScript event loop;
  a callback, a timer (for `threadDelay`), or a settling Promise resumes the threads.
* While a program has live callbacks the runtime stays alive after `main` returns, so JavaScript events can
  still call them. The program ends when `main` has finished and no callback is left.
* When all threads are blocked and nothing on the JavaScript side can wake one (no callback, no timer, no Promise
  being awaited), the threads blocked on an `MVar` get `BlockedIndefinitelyOnMVar`, as in a native program.
  A Promise cannot be cancelled: one that never settles counts as being awaited for the rest of the program,
  also when its thread has been killed (`killThread`), and no deadlock is detected then.
* Without a `main` (a module compiled with `-c`, whose foreign exports JavaScript calls) the program does not end,
  and blocked threads are not deadlocked: JavaScript can call an export at any time.
* A fatal runtime error, a JavaScript exception from an `unsafe` import, or a WebAssembly trap (also one while `main`
  is still running) stops the runtime.
  In the browser the page lives on, so every later call into Haskell throws an `Error` saying that the runtime
  has stopped, instead of running on a corrupted runtime.

#### Targets
| target | output | notes |
|---|---|---|
| `emscripten` | WebAssembly + JavaScript, for node | |
| `emscripten_js` | JavaScript only (`-sWASM=0`), for node | |
| `browser` | WebAssembly + JavaScript for the browser | no file system; `-Oz -sSUPPORT_LONGJMP=wasm`; 4M cell heap |
| `browser_rts` | as `browser`, but the program is fetched at run time | see below |
| `browser_js` | JavaScript only for the browser | `-O3`; 4M cell heap |

(`emscripten_web`, which also exists, is not for programs: it runs `mhs` itself in a web page, see `web-mhs/`.)

The browser targets use a 4M cell heap (about 60MB) instead of the default 50M, so that garbage collection,
which also releases the JavaScript values referenced from Haskell, happens regularly;
change it with `-optc -DHEAP_CELLS=N`.

The `browser` target compiles with `-Oz -sSUPPORT_LONGJMP=wasm`.
The evaluator uses `setjmp`, and with emscripten's default JavaScript implementation of `longjmp` every call
out of a function that uses `setjmp` goes through a JavaScript trampoline, which makes `-Oz` (which does not
inline) several times slower than `-O3`.
With WebAssembly exception handling (browsers since 2022) `-Oz` is as fast as `-O3` and about 12% smaller compressed.
`browser_js` has no WebAssembly and stays at `-O3`.

#### The browser runtime (`browser_rts`)
With `browser` every change of the program means running `emcc`.
`browser_rts` builds the runtime once; a program is then compiled to a combinator file in seconds
and fetched at run time:
```
mhs -tbrowser_rts [--embed-ffis PKG:...] -o rts.js Main src/runtime/web/rts-web.js   # once
mhs -o app.comb Main                                                                 # per change
```
`src/runtime/web/rts-web.js` fetches `app.comb` (or `Module.combUrl`, the `data-comb` attribute of the
script tag, or in node the `MHS_COMB` environment variable) and runs it.
The runtime's FFI table has the foreign imports of the program it was built with and of the `--embed-ffis`
packages; a program with other foreign imports needs a runtime built for it.
A `.combffi` file (`mhs -o app.combffi Main`) lists the foreign imports of the program after a `#####FFI` line, so a tool can tell when that is.

#### Embedded JavaScript files
JavaScript files can be embedded in the generated output by giving `FILE.js` on the command line
(e.g., a JavaScript library used via the FFI).
A target supports this if it has a `js` key in `mhs.conf` giving the C compiler option to use
(`js = "--pre-js"` for emscripten); for other targets the files are ignored.
Installed packages can also carry JavaScript files, in a `jsbits` directory next to the package
(mcabal puts the `js-sources` of a package there); these are embedded in the same way.

The embedded files go through emscripten's JavaScript optimizer, which removes definitions that nothing uses.
A definition is used when its name occurs in the code of a `foreign import javascript`
(or in JavaScript code that is used); a function reached only through a computed name
(`globalThis["f" + x]()`) is invisible to it.

## Preprocessor

Sadly, many Haskell packages need the C preprocessor. MicroHs uses `cpphs`, and the distribution contains the combinator code for it, so `make` builds `libexec/cpphs`. The compiler runs the `cpphs` in the `libexec` directory next to its own `bin` directory (`~/.mcabal/libexec` when installed), so it does not have to be in the `PATH`. If there is no such file, it runs the `cpphs` in the `PATH`. The symbol `__MHS__` is defined when compiling with MicroHs. As in GHC, so are `OS_HOST_OS` and `ARCH_HOST_ARCH` (and `OS_BUILD_OS` and `ARCH_BUILD_ARCH`), where `OS` and `ARCH` are the values of `System.Info.os` and `System.Info.arch`, which are the names GHC uses, e.g., `darwin_HOST_OS`, `linux_HOST_OS`, `aarch64_HOST_ARCH`, and `x86_64_HOST_ARCH`. On Windows the system is `mingw32` when the runtime is compiled with MinGW (as for GHC), and `windows` otherwise, e.g., with `cl`.

---

# Compiler

The compiler takes the name of a module (or a file name) and compiles it. The module should contain the function `main` of type `IO ()`, which is the entry point of the program. If no module is given, the compiler starts in interactive mode.

## Modules

A module `M.N` is looked for as the file `M/N.hs` (or `.lhs`, or `.hsc`, which is run through `hsc2hs`) in each directory of the module search path, which defaults to `.` and can be changed with `-i`. If it is not found there, the installed packages are searched (see [Packages](#packages)). If the name given on the command line ends in `.hs` or `.lhs` it is treated as a file name.

## Compiler flags

| Flag | Meaning |
| ---- | ------- |
| `-h`, `-?` | Print short usage |
| `--help` | Print all flags |
| `--version` | Print the version |
| `--numeric-version` | Print just the version number |
| `--info` | Print information about the compiler, as a Haskell list of pairs |
| `-v` | Increase verbosity (can be repeated) |
| `-q` | Be quiet |
| `-oFILE` | Output to `FILE`. If `FILE` ends in `.comb`, produce a combinator file. If it ends in `.c`, produce a C file. Otherwise compile the combinators together with the runtime system to produce an executable. Default is `out.comb`. |
| `-r` | Run the program directly instead of writing a file |
| `-c` | Leave out the runtime's C `main`, e.g., to build a library (see [Calling Haskell from C](#calling-haskell-from-c)) |
| `-eEXPR` | Evaluate `EXPR` (in the context of the given modules) |
| `--interactive` | Start interactive mode even with module arguments |
| `-iPATH` | Add `PATH` (colon separated) to the module search path |
| `-i` | Clear the module search path |
| `-aPATH` | Add `PATH` (colon separated) to the package search path |
| `-a` | Clear the package search path |
| `-PPKG` | Build package `PKG` from the given modules |
| `-Q PKG [DIR]` | Install package `PKG` (local file, `http(s)://` URL, or `mhs:NAME`), optionally into `DIR` |
| `-L[FILE\|PKG]` | List all modules of a package |
| `-pFILE` | Preload a package |
| `-tTARGET` | Select a target from `mhs.conf` (see [Targets](#targets)) |
| `-optc OPTION` | Pass an option to the C compiler |
| `-optl OPTION` | Pass an option to the C compiler for linking |
| `-XCPP` | Run `cpphs` on all source files |
| `-Dxxx`, `-Ixxx` | Passed to `cpphs` |
| `-F` | Run a preprocessor on the source files |
| `-pgmF CMD` | Use `CMD` as the `-F` preprocessor |
| `-optF FLAG` | Pass `FLAG` to the `-F` preprocessor |
| `-C[PATH]` | Read and write the compilation cache, optionally at `PATH` (default `.mhscache`) |
| `-CR[PATH]` | Only read the compilation cache |
| `-CW[PATH]` | Only write the compilation cache |
| `-z` | Compress the combinator code (LZMA) |
| `-b64` | Base64 encode the combinator code |
| `-T` | Generate dynamic function usage statistics |
| `-l` | Show every time a module is loaded |
| `-s` | Show compilation speed in lines/s |
| `-fno-code` | Type check only; do not generate code |
| `-ECMD` | Set the editor for the `:edit` command |
| `-interactive-print FUN` | Use `FUN` to print values in interactive mode |
| `--stdin` | Use stdin in the interactive system (no line editing) |
| `--embed-packages PKG:...` | Embed packages (and their FFI stubs) in an `mhs` binary |
| `--embed-ffis PKG:...` | Embed the FFI stubs of packages in an `mhs` binary |
| `-ddump-PASS` | Debug: print the program after `PASS`, one of `preproc`, `parse`, `derive`, `expandInst`, `typecheck`, `desugar`, `linked`, `toplevel`, `combinator`, `all` (see [Dump flags](#dump-flags)) |
| `--` | End of compiler arguments; the rest are passed to the program (with `-r`) |

Files ending in `.c`, `.o`, or `.a` on the command line are passed to the C compiler, and `.js` files are embedded in the output (for targets that support it).

With the `-v` flag the processing time for each module is reported, e.g.
```
importing done MicroHs.Exp, 284ms (91 + 193)
```
which means that processing `MicroHs.Exp` took 284ms, with parsing taking 91ms and type checking and desugaring taking 193ms.

### Compilation cache
With the `-C` flag the compiler writes its internal cache of compiled modules to `.mhscache` at the end of compilation.  At startup it reads this file if it exists, and validates the contents using an MD5 checksum of each file in the cache. This can make compilation much faster, since a cached module is not parsed and type checked again. Do **not** use `-C` when you are changing the compiler itself; if the cached data types change the compiler will probably just crash.

## Environment variables

* `MHSDIR` the directory where `lib/` and `src/runtime/` are expected to be.  By default this is found relative to the `mhs` binary.
* `MHSCPPHS` command to use for `-XCPP`.  Defaults to the `cpphs` that comes with `mhs`, see [Preprocessor](#preprocessor).
* `MHSHSC2HS` command to use for `.hsc` files.  Defaults to `hsc2hs`.
* `MHSPKGURL` base URL for prebuilt packages installed via `mhs:NAME` or `:install`.  Overrides `packageRepoUrl` in `mhs.conf` (default `https://augustss.github.io/MicroHs-packages`).
* `NO_COLOR` disables colored error messages.

## Interactive mode

If no module name is given, the compiler enters interactive mode.  You can also use `--interactive` to enter it after loading some modules. Normally input is read from the terminal with line editing (see below). With the `--stdin` flag, input is read as plain lines from standard input without line editing, which is useful when input is piped from a file or another program, e.g., `mhs --stdin < script.txt`.

At the prompt you can enter an expression to evaluate it, a top level definition (or an `import`) to add it, or a command starting with `:`. An expression of type `IO a` is run, and its result is printed unless it is `()`.  Any other expression is printed with `show`. If an expression uses a qualified name, e.g., `Data.Map.empty`, and the module is not imported, a qualified import is added automatically.

### Commands

Commands can be abbreviated to any unique prefix, e.g., `:t` for `:type`.

| Command | Meaning |
| ------- | ------- |
| `:quit` | Quit |
| `:{` | Start multi-line input, ended by a line with `:}` |
| `:clear` | Clear all definitions and imports |
| `:reload` | Reload all modules |
| `:delete PRE` | Delete the definitions (and imports) whose lines start with `PRE` |
| `:defs` | Show the current definitions |
| `:type EXPR` | Show the type of `EXPR` |
| `:kind TYPE` | Show the kind of `TYPE` |
| `:browse MOD` | Show what module `MOD` exports, with unqualified names |
| `:main ARGS` | Run `main` with the given arguments |
| `:save [FILE]` | Save the current definitions to a file |
| `:edit [FILE]` | Edit a file, or the location of the last error, and then reload |
| `:find NAME` | Edit the file containing the definition of `NAME` |
| `:install [PKG]` | Install a package (file, `http(s)://` URL, `mhs:NAME`, or bare `NAME`), or list available prebuilt packages if omitted |
| `:! CMD` | Run a shell command |
| `:set [OPT]` | Show the options, or set an option (see below) |
| `:help`, `:?` | Show the commands |

The options for `:set` are:
* `+s`/`-s` show evaluation statistics (time, reductions, and allocated cells)
* `+c`/`-c` show compilation time
* `+t`/`-t` show the type of each evaluated expression
* `+color`/`-color` use color in error messages
* `path=PATH` set the module search path
* `prompt=STR` set the prompt
* `prompt-cont=STR` set the prompt for continuation lines in multi-line input

The editor used by `:edit` and `:find` is set with the `-E` flag, e.g., `'-Eemacs +%d %s'`, where `%d` is replaced by the line number and `%s` by the file name.  The default is `vim +%d %s`.

### Line editing

The input line can be edited with Emacs-like keys:

| Key | Action |
| --- | ------ |
| Ctrl-A, Home | Go to beginning of line |
| Ctrl-E, End | Go to end of line |
| Ctrl-B, Left | Move back one character |
| Ctrl-F, Right | Move forward one character |
| Backspace | Delete the character before the cursor |
| Ctrl-D, Delete | Delete the character under the cursor |
| Ctrl-K | Delete to the end of the line |
| Ctrl-U | Erase the whole line |
| Ctrl-P, Up | Previous line in the history |
| Ctrl-N, Down | Next line in the history |
| Ctrl-R | Reverse incremental search in the history |
| TAB | Complete an identifier, module name, or keyword |
| Return | Submit the line |
| Ctrl-C | Interrupt a running evaluation |

During an incremental search (Ctrl-R), typed characters extend the search string, Ctrl-R finds the next older match, Backspace undoes the last step, and Ctrl-G aborts the search. Any other key accepts the found line and then performs its usual action.

All input lines are saved in `~/.mhsi`, which is read at startup so the history persists between sessions.

## Language server

`mhs-lsp` is a language server, using the [Language Server Protocol](https://microsoft.github.io/language-server-protocol/), that lets an editor use the compiler.  `make install` installs it in `~/.mcabal/bin`.  It gives
* error messages, when a file is opened or saved,
* the type of a name when the mouse hovers over it,
* go to definition,
* completion of names.

Types, definitions, and completion work for the top level names that are in scope (defined in the module or imported), but not for local variables.  The compiler stops at the first error, so there is at most one error message per file.

The server talks to the editor over standard input and output.  It finds modules and packages the way `mhs` does.  The source directory of each file the editor opens is added to the module search path; for a module `A.B.C` in `/x/y/A/B/C.hs` that is `/x/y`.  So are the `hs-source-dirs` of its package, as `mhs` gets them (`impl(mhs)` is true), from the nearest `.cabal` file in the directory of the file or above it.  Imported modules are read from disk, so changes in an imported module are seen when it is saved.

The flags are:
* `--on-change` check a file after every edit, not only when it is opened or saved
* `-v` log each check, and its time, on standard error
* `-iPATH` add `PATH` to the module search path
* `-aPATH` add `PATH` to the package search path
* `-CR[PATH]` start from a saved [compilation cache](#compilation-cache)
* `--lib-source=PATH` add `PATH` to the directories with package sources

The installed packages have no sources, so going to the definition of a library name only works with `--lib-source`.  For `base`, give it the `lib` directory of a MicroHs checkout of the same version; for a package from Hackage, the directory of its `.cabal` file.  The flag may be repeated, and `PATH` may have several directories separated by `:`.

There is a VS Code extension in [`src/LSP/vscode`](../src/LSP/vscode/README.md).  It also puts a **Run** link above `main`, which runs the program with `mhs -r`.  VS Code only starts the extension in a trusted folder, not in Restricted Mode.  For other editors, configure `mhs-lsp` as the language server for Haskell; [`src/LSP/README.md`](../src/LSP/README.md) shows how for Neovim, Helix, and Emacs, and describes how the server works.

## Targets

`mhs` compiles the combinators together with the runtime system using a C compiler. How this is done is controlled by the configuration file `mhs.conf` (installed in the `mhs` data directory), and the `-t` flag selects a target.  A target section looks like this:
```ini
[unix]
cc = "cc"
ccflags = "-w -Wall -O3"
cclibs = "-lm"
conf = "unix"
```
The keys are `cc` (the C compiler), `ccflags` (flags at the start of the command), `cclibs` (flags at the end), `conf` (which `src/runtime/` platform directory to use), `cout` (the flag for the output file, default `-o`), and `js` (the flag to embed a JavaScript file).

The distributed targets are:
* `unix` the default on non-Windows systems
* `unix_lto`, `unix_x86` with more aggressive optimization
* `debug` compile with `-g` instead of optimization
* `emscripten` generate JavaScript/WASM using `emcc`
* `emscripten_web` JavaScript/WASM for use in a web page with xterm.js
* `tcc` use the Tiny C Compiler
* `windows` the default on Windows, using `cl`
* `environment` take everything from the environment variables `CC`, `MHSCCFLAGS`, `MHSCCLIBS`, and `MHSCONF`

You can add your own targets to `mhs.conf`.

For example, with `emcc` and `node` installed:
```
mhs -temscripten Example -oout.js
node out.js
```
The generated JavaScript file contains the WASM code embedded as a blob. Running via JavaScript/WASM is almost as fast as running natively.

The `[mhs]` section of `mhs.conf` has the keys `packageDbPath` (the default package search path) and `packageRepoUrl` (the base URL for prebuilt packages, default `https://augustss.github.io/MicroHs-packages`, overridable via `MHSPKGURL`).

## Profiling

Compiling with `-T` adds a counter to every top level function. Running the program with `+RTS -T -RTS` then prints, when the program exits, how many times each function was called. Functions that were never called are left out. For example, for a module `Fib` whose `main` computes `fib 20`:
```
$ mhs -T Fib -ofib
$ ./fib +RTS -T -RTS
...
Fib.fib                                                           21891
```
Only code compiled with `-T` has counters, so, e.g., functions from installed packages are not counted.

For overall numbers, use `+RTS -v -RTS`, which prints the number of reductions, allocated cells, garbage collections, etc. In interactive mode, `:set +s` shows the time, reductions, and allocated cells for each evaluation.

### Sampling hot function nodes

`+RTS -S -RTS` samples the evaluation, and prints the hottest function nodes of the graph when the program exits. It is also how the JIT finds what to compile: with `+RTS -j -RTS` the nodes that get hot are compiled to machine code (see [Compiling functions to machine code](#compiling-functions-to-machine-code)). It needs no special compilation, but the runtime must have been compiled with `WANT_SAMPLE` (the default on Unix).

In a combinator graph most functions only exist at run time: a function value is any partial application, e.g., an overloaded function applied to its dictionary. So what is sampled is function nodes in the graph, not definitions.

Every `N` reductions (`-S[N]`, default 1000) the sampler looks at the spine of the node that is being evaluated. The application nodes inside the outermost one are the candidates: partial applications and their parts. The outermost node is not a candidate, since it is the redex, which is overwritten in place, e.g., by every iteration of a loop. Each candidate is counted by its address in a hash table. A node that is built for one call never shows up again, so only shared nodes get counts. Of the candidates that recur, the outermost one that is not a redex is taken to be the function, and gets a count as the outermost. (A redex is an expression whose value is a function, e.g., `C f g x` applied to `y`; it recurs while it is evaluated, but it is evaluated once, and the function is inside it.) When that count reaches the threshold (`-S[N,T]`, default 8), the node is hot.

The report has the share of the samples that had a recurring candidate, the number of nodes that got hot, and the 30 nodes with the most hits: their hits, how often they were the outermost, their address, and the head of their spine. The 10 hottest nodes are also written to `mhs-sample-NN.comb` in the current directory, in the [combinator file format](COMB.md), which `hReflect` from `Mhs.Reflect` turns into lambda expressions.

Sampling costs nothing when it is off, and about 3% of the time when it is on (1% more instructions, measured on a compile of the compiler): the evaluator already counts down the reductions of a thread's time slice, and with sampling it counts down a sample interval instead, and the time slice is as many of them as fit in it. The limits, and why:
* One sample per 1000 reductions. Sampling every 10 reductions finds the same hot nodes at the same time, so coarse sampling is good enough.
* A table with an entry per 256 cells of the heap, rounded up to a power of 2, i.e., 2^18 entries for the default heap. The recurring nodes are live, so the heap bounds how many there can be. A node that misses its slot decrements the count there, and takes the slot over when it reaches 0, so the slot keeps the node that is hit most. With 2^14 entries about 10% of the recurring nodes in the compiler were lost to collisions.
* At most 32 nodes down a spine, to bound the cost of a sample.
* A threshold of 8. That gives a good trade-off between speed and code size: a compile of the compiler takes ~3.6 s (~13 MB of code), compared to ~4.1 s (~8 MB) at a threshold of 20.
* Entries for nodes that are freed are dropped at every garbage collection, since their addresses are reused.

### Compiling functions to machine code

`compile` from `Mhs.Compile` compiles a function to machine code, with the JIT compiler in the runtime (see [JIT.md](JIT.md) for how it works internally):
```haskell
import Mhs.Compile

nfib :: Int -> Int
nfib n = if n < 2 then 1 else nfib (n - 1) + nfib (n - 2) + 1

main :: IO ()
main = do
  let nfib' = compile nfib
  print (nfib' 30)
```
`compile f` is a function that does what `f` does. It is compiled when it is first used; `compileIO :: a -> IO a` compiles when the action is run.

What is compiled is the function value as it is in the graph when it is compiled, i.e., a partial application and the partial applications it is made of (see [Sampling hot function nodes](#sampling-hot-function-nodes)). So `compile (f d)` compiles `f` for the dictionary `d`. Only what has been evaluated is code, so compile a function after it has been used, not before. The code calls the evaluator for what it does not contain: redexes (which is where `error` calls are), values that are not functions, and functions that are too far away (code for at most 4000 application nodes is compiled at a time). A function that is used and is already compiled is not called: it is compiled again as a part of the new function, from what it was compiled from. The exception is a recursive function, which is a function of its own, and is called.

The JIT compiler is included in runtimes with the assembly evaluator: ARM64 and x86-64 on Unix (`WANT_JIT`, which follows `HAS_ASM`). In other runtimes `compile` returns its argument, and it does that everywhere for what is not a function and for what it cannot compile. A compiled function is [serialized](#serialization) as the function it was compiled from, and it is compiled again when it is read and used. (The compiler makes some functions of its own out of parts of a function, e.g., out of a local function. Such a function is serialized as a graph that the compiler makes for it.)

`+RTS -j -RTS` compiles without any `compile` in the program: each function node that the sampler finds hot is compiled, and the node is made an indirection to the code, so everything that uses the function uses the code from then on. `-j[N[,T]]` sets the sample interval and the threshold, as for `-S`. With `-S` as well, the report at exit also has the number of nodes that were compiled, why the others were not, and the size of the code. A compile of the compiler takes ~4.0 s with `-j` and ~12.2 s without (Apple Silicon, December 2026). It is off by default, and a function with ticks (see [Profiling](#profiling)) is not compiled, so the counts stay right.

`+RTS -dj[MASK] -RTS` (or `compileDebug :: Int -> a -> a` from `Mhs.Compile`) prints what is compiled, controlled by a bit mask (`1`: extracted combinators, `2`: decompiled lambda expression, `4`: commuting case conversion, `8`: lambda-lifted functions, `16`: abstract assembly, `32`: assembly and machine code; bare `-dj` enables bits `2|4|8|16|32`). First the lambda expression that the function was decompiled to, after `=== JIT decompiled ===`. If the compiler rearranges it (it moves a `case` into a `case` that it scrutinizes), the result follows after `=== JIT converted ===`. The compiler makes functions of its own out of parts of it, e.g., out of a local function, and then comes each function that is compiled, with its lambda expression and its code. The code is a list of blocks, e.g., `ALLOC_BLOCK 2 L2`, each followed by its machine instructions:
```
=== JIT self arity=1 nbytes=596 nrefs=1 ===
\ x1 ->
  case < x1 2 of
    C_0_0 ->
      + (+ (self (- x1 1)) (self (- x1 2))) 1
    C_1_0 ->
      1
; CHECK_STACK 3 L14
  0000: d1006288    sub x8, x20, #24
  0004: eb15011f    cmp x8, x21
  0008: 540013a3    b.lo L14
; CHECK_ARITY 1 L0
  000c: cb140268    sub x8, x19, x20
...
```

## Debugging

* `Debug.Trace` has the usual `trace` functions.
* `-ddump-PASS` prints the program after a compiler pass, e.g., `-ddump-combinator` prints the combinator code of each definition (see [Dump flags](#dump-flags)).
* `+RTS -v -v -v -RTS` prints the whole program after it has been loaded, in the readable form of the [combinator file format](COMB.md#human-readable-format).
* `cuprint` from `Mhs.Print` prints the combinator graph of a value as it is at the moment, in the same form. `cprint` first evaluates the value fully and simplifies it, but this is fragile.

---

# Runtime flags

Programs compiled with MicroHs, including `mhs` itself, take runtime flags between `+RTS` and `-RTS`. All other arguments are passed to the running program.

* `-HSIZE` set the heap size to `SIZE` cells. `SIZE` can be suffixed by `k`, `M`, or `G`. The default is `50M`.
* `-gSIZE` set a soft garbage-collection limit of `SIZE` cells (`k`, `M`, or `G` suffix). Triggers GC before the hard `-H` heap limit is reached, with hysteresis (`max(SIZE, 2 * live)` after GC) to avoid thrashing. Disabled by default (`0`).
* `-KSIZE` set the stack size to `SIZE` entries. `SIZE` can be suffixed by `k`, `M`, or `G`. The default is `300k`.
* `-v` print statistics when the program exits, e.g., the number of reductions, allocated cells, garbage collections, and functions compiled to machine code, with the time that the compiler took. Can be repeated for more output.
* `-T` print how many times each function was called, for a program compiled with `-T` (see [Profiling](#profiling)).
* `-B` ring the bell on every garbage collection.
* `-S[N[,T]]` sample the evaluation about every `N` reductions (default 1000), and print the hottest function nodes when the program exits; a node is hot when it has been the function in `T` samples (default 8). Only in a runtime compiled with `WANT_SAMPLE` (see [Sampling hot function nodes](#sampling-hot-function-nodes)).
* `-j[N[,T]]` compile the function nodes that get hot to machine code while the program runs; `N` and `T` are as for `-S` (see [Compiling functions to machine code](#compiling-functions-to-machine-code)). In a runtime without the JIT compiler it does nothing.
* `-jj[N[,T]]` like `-j`, and flashes `*JIT*` on `stderr` while each compilation is running.
* `-dj[MASK]` print what the JIT compiler compiles, controlled by an optional bit mask (`1`: extracted, `2`: decompiled, `4`: commuting case, `8`: lambda lift, `16`: abstract assembly, `32`: assembly + machine code; default `62`; see [Compiling functions to machine code](#compiling-functions-to-machine-code)). Only in a runtime with the JIT compiler.
* `-rFILE` read the combinators from `FILE` instead of `out.comb` (for `mhseval`).
* `-oFILE` read the program, run a garbage collection, and write the resulting graph to `FILE`.

For example, `./prog +RTS -H1M -v -RTS hello` runs `prog` with a heap of 1M cells and prints statistics at the end, and the program gets the single argument `hello`.

The heap and the stack have a fixed size; they do not grow. A program that runs out of heap stops with the error `heap exhausted`, and one that runs out of stack stops with `stack overflow`. Run it again with a bigger `-H` or `-K`.

Memory allocated outside the cell heap via `malloc` (bytestrings, arrays, `ForeignPtr` buffers, and `Integer` digits) is also tracked: a garbage collection runs when 64 MB of net external memory has been allocated since the last collection (scaled up with live cell heap size, and capped at the size of the cell heap).

---

# Packages

To avoid compiling everything from source every time, modules can be precompiled into packages. A package is a set of modules that are compiled together and then installed in a known place. Packages can depend on other installed packages.

`mhs` needs no extra flags to use installed packages; all installed packages are always visible. When compiling to an executable, only the parts of a package that are actually used are included.

## Creating and installing a package with `mhs`

To build a package, use `mhs -Ppackage-name -opackage-name.pkg modules...`, where `modules...` are the modules to expose from the package.  Other modules that are needed are included automatically.

To install a package, use `mhs -Q PKG [install-dir]`, where `PKG` can be:
* a local `.pkg` file, e.g., `mhs -Q package-name.pkg`
* a URL (`http://...` or `https://...`), which downloads the `.pkg` file and installs it if all its dependencies are already installed (missing dependencies are an error)
* `mhs:NAME` (or `mhs:NAME-VERSION`), which fetches the prebuilt package and any missing dependencies for the current `mhs` version from the package repository (`https://augustss.github.io/MicroHs-packages` by default)

If `install-dir` is left out, the package is installed in the first writable directory in the package search path. On native systems fetching uses `curl`; in the web version (`web-mhs`) it uses the browser `fetch` API. Interactively, `:install PKG` does the same (bare `NAME` is treated as `mhs:NAME`, and `:install` with no argument lists available prebuilt packages).

To list the modules in a package, use `mhs -Lpackage-name.pkg`.

## MicroCabal (`mcabal`)

Normally you don't call `mhs` directly to build packages. Instead you use `mcabal`, a reimplementation of a subset of Cabal, which is included with MicroHs. It reads the package's `.cabal` file and does the right thing.

* `mcabal install` builds and installs the package in the current directory.
* `mcabal install PKG` downloads `PKG` from Hackage, then builds and installs it.  Add `-r` to also install missing dependencies.
* `mcabal install --git=URL [--dir=DIR] PKG` gets the package from a git repository instead.
* `mcabal build`, `mcabal test`, and `mcabal clean` do the obvious things.
* `mcabal update` gets a new set of consistent package versions from Stackage.

To get a consistent set of packages, MicroCabal uses Stackage (nightly by default) to pick package versions. It assumes a Unix-like system with `curl` (or `wget`, if `MICROCABAL_USE_WGET` is set) and `tar`.

## Installed package organization

Packages are installed in `~/.mcabal/` (or `$CABALDIR`) with the following layout:
* `bin/` installed binaries, initially `mhs`, `mcabal`, and `mhs-lsp`
* `libexec/` programs that `mhs` runs, i.e., `cpphs`
* `mhs-VER/` installed files for a given `mhs` version
* `mhs-VER/packages/` a `PKG.pkg` file for each library package and (maybe) a directory `PKG/` that contains `data/`, `include/`, and `cbits/` for the package
* `mhs-VER/.../MODULE.txt` a file for each installed module, containing the name of the package that has that module

There can only be one version of a package installed in a directory. If you need multiple versions, use different directories and the `-a` flag. There are no checks for consistency among packages, and packages compiled with different versions of the compiler are not compatible.

## Embedding packages in `mhs`

Normally `mhs` finds packages in the package search path, but packages can also be built into the `mhs` binary itself, e.g., to get a compiler that does not need any installed packages. When compiling the compiler (the module `MicroHs.Main`), the flag `--embed-packages PKG1:PKG2:...` puts the given packages into the binary. They are loaded when `mhs` starts, as if they were installed. For example:
```
mhs -i -imhs -isrc MicroHs.Main --embed-packages base -omhs-base
```
When running a program directly (`-r`), in the interactive mode, or when generating a `.comb` file, a foreign import can only call C functions that are in the `mhs` binary. `--embed-ffis PKG1:PKG2:...` includes the C wrappers for the foreign imports of the given packages, without embedding the packages themselves. `--embed-packages` does this for the packages it embeds.

## Porting a package

Hackage is full of great packages; unfortunately most of them contain some GHC specific code. Some compile as is, many need small changes.  Here are some tips:
* Use CPP to make MicroHs specific changes, testing `#ifdef __MHS__`.
* In the `.cabal` file you can use `if impl(mhs)` conditionals, and `mhs-options:` for MicroHs specific flags.
* GHC specific modules (e.g., `GHC.Exts`) are often only partially available.  Those that exist are in `base`; they used to be the `ghc-compat` package.
* Things that commonly need fixing are unboxed types and primitives, Template Haskell, and unsupported extensions.

When you have a working port, please try to get the changes upstream, and report the status.

## Available packages

Included in `base` (and installed with the compiler): `array`, `bytestring`, `deepseq`, `directory`, `hashable`, `process`, `stm`, `text` (with varying degrees of completeness).

Some important packages that are known to work: `containers`, `transformers`, `mtl`, `parsec`, `filepath`, `time`, `random`, `QuickCheck`, `hspec`, `HUnit`, `pretty`, `prettyprinter`, `optparse-applicative`, `unordered-containers`, `async`, `split`, `fgl`, `cpphs`.

`make -f Makefile.packages` installs a large set of packages that are known to compile. There is also a [spreadsheet with the status for many packages](https://docs.google.com/spreadsheets/d/1e0dbUg5uuFKNwgMpwtBnYRldPCYYyBqYfsbyhEjf5bU/edit?usp=sharing). If a package is not listed it just means that nobody has reported success or failure with it.  Please do so.

---

# Implementation

## Compiler

The compiler is written in MicroHs and lives in `src/MicroHs/`. It can also be compiled with GHC (`make bin/gmhs`) and with a slightly patched Hugs (see below). When compiling with GHC, the `ghc/` directory provides some compatibility modules. The compiler also uses some modules of `base`, which are in `lib/libmhs`, so that GHC and Hugs can compile them too; they import `MiniPrelude`, which `ghc/` and `hugs/` provide as well.

The compiler pipeline is:
1. Lexing and layout processing (`Lex`), and parsing to an abstract syntax tree (`Parse`, `Expr`).
2. Deriving instances (`Deriving`).
3. Fixity resolution (`Fixity`) and type checking (`TypeCheck`, `TCMonad`), which also translates type classes to dictionary passing.
4. Desugaring to a simple lambda calculus (`Desugar`, `Exp`), where constructors and `case` become special combinators (`EncodeData`), see [Data type encoding](#data-type-encoding).
5. Translation to combinators by bracket abstraction, with optimizations (`Abstract`), see [Combinators](#combinators).
6. Serialization of the combinator graph (`ExpPrint`), optionally compressed and turned into a C array (`MakeCArray`), see [Combinator file format](COMB.md).

Other important modules:
* `Main` decodes flags and drives everything.
* `Compile` finds, compiles, and caches modules, and builds packages.
* `CompileCache`, `Package` the compilation cache and the package format.
* `Interactive` the REPL.  It uses `Translate`, which converts combinators directly to runnable values.
* `FFI` generates C wrappers for foreign imports and exports.
* `Builtin`, `SymTab`, `Ident`, `IdentMap`, `Graph` (strongly connected components), `StateIO`, and `Config`.

### Dump flags

The `-ddump-PASS` flags print the program at different stages of compilation, which is useful when working on the compiler. Several flags can be given at once, and `-ddump-all` turns on all of them.

The following flags print each module as it is compiled. Modules that are loaded from the compilation cache or from an installed package are not compiled, so they are not printed.
* `-ddump-preproc` the source text, after preprocessing with `cpphs` or the `-F` preprocessor, if any.
* `-ddump-parse` the syntax tree after parsing. Fixities have not been resolved yet, so all operators are shown as left associative, e.g., `a + b * c` is shown as `(a + b) * c`. Numeric literals are shown with a `%`.
* `-ddump-derive` the module after the class declarations have been expanded and instances have been derived. Each class method has got a default definition, `m$dflt`, and each type has got its derived instances, including the automatic `Typeable` instance and the `HasField` instances for record fields.
* `-ddump-expandInst` as above, and each instance has also been turned into a dictionary, `inst$C@T`. It is the class's dictionary constructor, `C$C`, applied to the superclass dictionaries and the methods.
* `-ddump-typecheck` the module after type checking. All names are fully qualified, and type class constraints have become explicit dictionary arguments.
* `-ddump-desugar` the module after desugaring to a simple lambda calculus. Pattern matching has been turned into the `case` combinators, and constructors into `C_k_n` (see [Data type encoding](#data-type-encoding)).

The following flags print the whole program, including the library, so the output is large.
* `-ddump-combinator` every definition of every module after translation to combinators, in readable form.
* `-ddump-linked` the definitions that are used by `main`, which are the ones that end up in the output. They are shown in the postfix syntax of the [combinator file format](COMB.md), but with the original names.
* `-ddump-toplevel` all definitions, including those from packages embedded with `--embed-packages`, in the same syntax as `-ddump-linked`.

### Bootstrapping

The repository contains the compiler itself compiled to combinators (as C code) in `generated/mhs.c`. This is how `mhs` is built from just the C compiler.

To rebuild the compiler after changing it, use `make newmhs` (or `make newmhsz` to compress). `make bootstrap` recompiles the compiler twice and compares the outputs to make sure the new compiler still works.

MicroHs can also be built from scratch in the sense of [bootstrappable.org](https://bootstrappable.org/), using Hugs (`make bin/hmhs`).  This needs [a slightly patched version of Hugs](https://github.com/augustss/hugs98-plus-Sep2006), to work around undefined behavior with arithmetic overflow.

## Combinators

Bracket abstraction (`Abstract`) removes all lambdas using `S`, `K`, and `I`. A number of rewrites then introduce the other combinators, which give smaller code and fewer reductions. Some rewrites remove combinators altogether, e.g., `S K x` → `I`, `S (K x) (K y)` → `K (x y)`, `S (K x) I` → `x`, `B I x` → `x`, and `Y (K x)` → `x`.

| Combinator | Reduction | Introduced by |
| ---------- | --------- | ------------- |
| `S`   | `S x y z = x z (y z)` | bracket abstraction |
| `K`   | `K x y = x` | bracket abstraction |
| `I`   | `I x = x` | bracket abstraction |
| `B`   | `B x y z = x (y z)` | `S (K x) y` → `B x y` |
| `C`   | `C x y z = x z y` | `S x (K y)` → `C x y` |
| `S'`  | `S' x y z w = x (y w) (z w)` | `S (B x y) z` → `S' x y z` |
| `C'`  | `C' x y z w = x (y w) z` | `C (B x y) z` → `C' x y z` |
| `B'`  | `B' x y z w = x y (z w)` | `B B` → `B'` |
| `C'B` | `C'B x y z w = x z (y w)` | `C' B` → `C'B` |
| `A`   | `A x y = y` | `K I` → `A` |
| `U`   | `U x y = y x` | `C I` → `U` |
| `Z`   | `Z x y z = x y` | `B K` → `Z` |
| `K2`  | `K2 x y z = x` | `Z K` → `K2`, `K (K x)` → `K2 x` |
| `P`   | `P x y z = z x y` | `C (C I x) y` → `P x y`, `B C (C I)` → `P` |
| `R`   | `R x y z = y z x` | `C C` → `R` |
| `O`   | `O x y z w = w x y` | `B (B K) P` → `O` |
| `Y`   | `Y x = x (Y x)` | recursive `let` |

The runtime implements `Y x` by making the redex point to itself, so it builds a cyclic graph. A combinator that returns one of its arguments (e.g., `I`, `K`, and `A`) overwrites the redex with an indirection; the others overwrite it with the result, allocating cells for the new inner applications. The rewrites can increase the arity of an expression, so the saturated `B'` and `Z` reductions update their 2-argument subexpression to share `x y`, while under-applied `B' x y` → `B (x y)`, `Z x y` → `K (x y)`, `K2 x y` → `K x`, `R x y` → `C y x`, and `C'B x y z` → `B (x z) y` are handled by GC reductions instead. This keeps the sharing (full laziness) of the original code.

When the program has been loaded, the garbage collector also does reductions that make the graph smaller or preserve sharing, e.g., `I x` → `x`, `K x y` → `x`, `K2 x y` → `K x`, `B' x y` → `B (x y)`, `Z x y` → `K (x y)`, `R x y` → `C y x`, and `C'B x y z` → `B (x z) y`. A program can ask for this with `performGCWithReduction` from `System.Mem`.

Besides combinators, the code contains literals, the data type combinators described below, and primitive operations such as `+`, `==`, `seq`, and the IO operations. The runtime lists them all in the `primops` table in `src/runtime/eval.c`.

## Data type encoding

Data types are not encoded as functions; the runtime handles constructors and `case` directly. The encoding is generated by `EncodeData`.

### Constructors
Constructor number `k` with `n` fields is the combinator `C_k_n`, where the constructors are numbered from 0 in the order they appear in the `data` declaration. A value is the constructor applied to its fields. For example, with `data Maybe a = Nothing | Just a`, `Nothing` is `C_0_0` and `Just 42` is `C_1_1 42`. A constructor applied to at most `n` arguments is in weak head normal form. A constructor with strict fields is a function that evaluates those fields before building the value, e.g., `\ x y -> seq x (C_0_2 x y)` when the first field is strict. A `newtype` constructor is just `I`.

The runtime knows the encoding of a few types, since some primitives take or return them:

| Type | Constructors |
| ---- | ------------ |
| `Bool` | `False` = `C_0_0`, `True` = `C_1_0` |
| `Ordering` | `LT` = `C_0_0`, `EQ` = `C_1_0`, `GT` = `C_2_0` (returned by the comparison primitives, e.g., `icmp` and `bscmp`) |
| `Maybe a` | `Nothing` = `C_0_0`, `Just` = `C_1_1` (returned by, e.g., `tryTakeMVar` and `deRefWeak`) |
| `[a]` | `[]` = `C_0_0`, `(:)` = `C_1_2` |
| tuples | `()` = `C_0_0`, `(,)` = `C_0_2`, `(,,)` = `C_0_3`, ... |

The runtime also knows the `Exception` class, so that it can show an exception that has no handler. It does that with `D_2 (U (K2 A))`, i.e., a `case` on the `SomeException`, whose fields are the `Exception` dictionary and the exception itself, that selects `displayException` from the dictionary and applies it to the exception. This code is built by the runtime (`combShowExn` in `src/runtime/eval.c`), so a change to `SomeException` or to the `Exception` class in `Control.Exception.Internal` must be reflected there.

### Case
A `case` on a type with `m` constructors normally becomes
```
D_a0_..._a{m-1} f0 ... f{m-1} e
```
where `e` is the scrutinee, `ak` is the number of fields of constructor `k`, and the arm `fk` is a function of those fields. Arms that are not in the `case` are filled in with the default alternative, which ignores the fields. For example:
```
case xs of { [] -> a; y:ys -> b }    becomes    D_0_2 a (\ y ys -> b) xs
if c then t else e                   becomes    D_0_0 e t c
```
Mutually recursive local definitions are combined into a tuple `v`, and the `i`th of `n` components is selected with `D_n (\ x1 ... xn -> xi) v`.

The runtime does not need the arities `ak`, since a constructor knows its number of fields. They are there so that the combinator code can be turned back into lambda expressions, e.g., by `Mhs.Reflect`: after bracket abstraction the number of fields cannot be read from an arm (`\ x xs -> x` is just `K`). Below, `D_m` stands for a dense `case` with `m` arms.

If the type has more than 4 constructors and fewer than 3/4 of them have an arm, a sparse `case` is used instead:
```
E_k1_n1_..._km_nm d f1 ... fm e
```
Here `m` is the number of arms, `d` is the default, and the arm `fj` is for constructor `kj`, which has `nj` fields. The arms are sorted by constructor number. Since the constructor numbers are part of the combinator, bracket abstraction cannot separate them from the `case`. Below, `E_m` stands for a sparse `case` with `m` arms.

The scrutinee comes last so that `\ x -> case x of ...` becomes just `D_m f0 ... f{m-1}` after bracket abstraction, without any extra combinators.

### Evaluation
The constructor and `case` combinators take no space in the heap. Their tag, the constructor number, and the number of fields (or arms) are stored in the pointer itself (see [Memory layout](#memory-layout)). There are 11 bits for the constructor number and 8 bits for the number of fields. A `D_m` or `E_m` uses those 19 bits for an index into a table of case arities, where each entry holds `m`, the arities, and for an `E_m` the constructor numbers. Equal entries are shared, and the table is never freed.

To reduce `D_m f0 ... f{m-1} e`, the runtime leaves the arms on the stack, pushes a marker, and evaluates `e`. When the evaluation of `e` reaches a constructor `C_k_n` applied to its `n` fields, the marker is right below it on the stack. The runtime then selects the arm `fk` and overwrites the case redex with `fk e1 ... en`, which needs `n-1` new cells (or with an indirection to `fk` when `n` is 0). For `E_m`, the arm is found by binary search on the constructor numbers in the table, and if there is no match the result is `d`. A constructor that is not directly above a marker is a value.

### Class dictionaries

Type classes are translated to dictionary passing, but dictionaries do not use the constructor encoding. A dictionary is a function that applies its argument to the superclass dictionaries and the methods, in the order they are declared. The dictionary constructor for a class `C` with `n` components is
```
C$C = \ x1 ... xn f -> f x1 ... xn
```
and the component number `i` is selected by
```
\ d -> d (\ x1 ... xn -> xi)
```
After bracket abstraction a selector is just a few combinators. For example, `pure`, which is the second of the six components of `Applicative`, is `U (K (Z (Z K2)))`.

## Runtime

The runtime system is written in C and is mainly in `src/runtime/eval.c`. It is a graph reduction machine for combinators, with primitive operations for built in types and for executing IO operations. The C code is reasonably portable and has no dependencies beyond a C compiler and (optionally) a C library.

The runtime also contains:
* A mark-scan garbage collector.
* Lightweight threads (for `Control.Concurrent`, `MVar`, and STM), with non-blocking IO where available. Threads are preemptive: the running thread is switched out after a fixed number of reductions, 100000 by default. This can be changed by compiling the runtime with `-DSLICE=N`, e.g., `mhs -optc -DSLICE=10000 ...`.
* Concurrent engines (`Mhs.Engine`, enabled with `WANT_ENGINES`), each running an isolated evaluator in its own OS thread and communicating via `ByteString` mailboxes.
* Weak pointers with finalizers. When the key of a weak pointer dies, its finalizer runs in a new thread, so output from a finalizer can be interleaved with output from other threads.
* Bignums for `Integer`, using [imath](https://github.com/creachadair/imath) (included) or [GMP](https://gmplib.org/). There is also an implementation in Haskell (see [Implementations of `Integer`](#implementations-of-integer)).
* Serialization and deserialization of arbitrary expressions, preserving sharing and cycles, using the [combinator file format](COMB.md). The only exceptions are C pointers (e.g., file handles) other than `stdin`, `stdout`, and `stderr`.
* LZMA/LZ77 decompression and Base64 decoding, for compressed combinator code.
* Buffered file I/O with UTF-8 encoding.

### Types
Some types are primitive and known by the runtime, e.g., `Int`, `Word`, `Double`, `Float`, `Ptr`, `IO`, and arrays. The function type, `->`, is (of course) also built in. All other types are defined in Haskell, and the compiler encodes them with constructor and `case` combinators. The runtime knows how booleans, orderings, `Maybe`, lists, and tuples are encoded (see [Data type encoding](#data-type-encoding)).

### Memory layout
Memory is allocated in cells.  Each cell has room for two pointers (two words, typically 16 bytes), so it can represent an application node.  A few bits indicate if the cell is an application or something else. If it is something else, one word is a tag, e.g., an integer or an indirection, and the other word stores the payload, e.g., the integer value.

Cells are aligned, so the two lowest bits of a real pointer are always 0. A pointer whose lowest bits are `10` does not point anywhere; instead it holds a tag, e.g., a combinator, a primitive, or a constructor. Such values take no space in the heap.

There is a bitmap with one bit per cell. Allocating a cell consists of finding the next free cell using the bitmap and marking it as used; in practice whole runs of free cells are claimed at once. The garbage collector clears the bitmap and then marks every reachable cell. There is no explicit scan phase, since that is baked into the allocation. Allocation is fast, assuming the CPU has some kind of find-first-set instruction.

### The evaluator

The evaluator, `evali`, reduces an expression to weak head normal form. It walks down the left spine of applications, pushing each application node on the stack, until it finds something that is not an application, e.g., a combinator. If the stack has enough arguments, the combinator is reduced by overwriting the topmost application node of the redex with the result, so the result is shared. Otherwise the expression is already in weak head normal form, and the evaluator returns. Indirection nodes are followed and short-circuited on the way. A reduction that allocates cells first makes sure that there are enough free cells, and runs a garbage collection if needed. The roots for the garbage collector are the stack, the threads, and some global tables.

There is a single stack. A recursive call of the evaluator uses the part above its caller's part, but recursive calls are avoided where possible, since they also use C stack. A strict primitive, e.g., `+` on `Int`, pushes a marker and evaluates one argument. When the evaluator returns to the marker, it changes the marker and evaluates the other argument, and when it returns to the changed marker, it performs the operation. `case` works in a similar way (see [Data type encoding](#data-type-encoding)).

An IO action is a function that takes a world token and returns a pair of the result and a new world token. The pair is Scott encoded with `P` (`P r w k = k r w`), so `return` is just `P`, and `>>=` is just `C`: `C m f w = m w f`, and when `m w` has been reduced to `P r w'`, this is `f r w'`. `unsafePerformIO` applies the action to a world token, and selects the result with `K`. The primitive IO operations return their results in the same way.

`catch` sets up a handler with `setjmp`, and evaluates the protected action with a recursive call of the evaluator. Throwing an exception does a `longjmp` to the innermost handler, which runs the handler action. An exception that is not caught kills the thread, and the program if it is the main thread.

Each thread has a root node, its IO action applied to a world token, and the scheduler evaluates the root of the thread at the front of the run queue. When the thread's time slice runs out, or the thread blocks, e.g., on an `MVar`, the thread's stack is simply thrown away, and the next thread runs. All reductions have been done in place in the graph, so evaluating the root again later resumes the computation where it left off. Exception handlers are set up again when the evaluation passes the `catch`.

### Configuration
The runtime is configured for each platform by a `config.h` in a subdirectory of `src/runtime/`. It contains a number of `WANT_` macros that select functionality, e.g., `WANT_STDIO` (file I/O), `WANT_FLOAT32`/`WANT_FLOAT64` (floating point), `WANT_INT64` (64 bit integers on 32 bit platforms), `WANT_IMATH` and `WANT_GMP` (which implementation of `Integer` to use), `WANT_DIR`, `WANT_TIME`, `WANT_SOCKET`, `WANT_THREADS` (thread pool for `safe` FFI), `WANT_ENGINES` (concurrent engines), etc. It also defines how to do platform specific things, such as finding the first set bit. Platform specific code goes in `extra.c` in the same directory.

Some other macros control how the runtime works. These are set in `config.h`:
* `GCRED` do some reductions during garbage collection (see [Combinators](#combinators)).
* `INTTABLE` share the cells for small integers (from -10 to 255).
* `SANITY` do some sanity checks during evaluation.
* `STACKOVL` check for stack overflow.
* `WANT_SAMPLE` include the sampler for hot function nodes, `+RTS -S` (see [Sampling hot function nodes](#sampling-hot-function-nodes)). It is on in `unix/config.h`.
* `WANT_KPERF` make `+RTS -v` also print the number of instructions executed, using the CPU's performance counters. This only works on some CPUs, see the comment in `unix/config.h`.

These have defaults, and can be set with `-D`, e.g., `mhs -optc -DMARK_PFQ=0 ...`:
* `BUMP_ALLOC` (default 1) allocate cells by moving a pointer through a run of free cells, instead of searching the bitmap for each cell.
* `MARK_PFQ` (default 16) the number of cells the garbage collector prefetches while marking; 0 turns prefetching off.
* `SLICE` (default 100000) the number of reductions in a thread's time slice.
* `HEAP_CELLS` and `STACK_SIZE` the default heap and stack sizes (see [Runtime flags](#runtime-flags)).

### Implementations of `Integer`
There are three implementations of `Integer`:
* [imath](https://github.com/creachadair/imath), a small bignum library in C, which is included in the runtime. This is the default.
* [GMP](https://gmplib.org/), which must be installed separately. To use it, uncomment the first few lines in the `Makefile`, and adjust where the C compiler finds GMP. To switch between using and not using GMP you need to do `make clean`.
* An implementation in Haskell, in `lib/no-gmp`. It is slower, but the runtime does not need any bignum code. It is used when the runtime has neither imath nor GMP, i.e., when both `WANT_IMATH` and `WANT_GMP` are 0. The `micro` configuration sets them so, and with the `unix` configuration you can compile the runtime with `-DWANT_IMATH=0`.

imath and GMP have the same interface, so the Haskell code in `lib` is the same for both. The Haskell implementation replaces two modules, `Data.Integer_Type` and `Data.Integer.Internal`, which are in `lib/no-gmp`. The library code and the runtime must agree: code compiled for imath or GMP calls C functions that a runtime without them does not have, and it fails with an error like `FFI unknown mpz_cmp`. To compile a program that uses the Haskell implementation, put `lib/no-gmp` before `lib` in the module search path, and compile the runtime without imath, e.g., with `$MHSDIR` being the MicroHs source directory:
```
mhs -i -i. -i$MHSDIR/lib/no-gmp -i$MHSDIR/lib -optc -DWANT_IMATH=0 Prog -oprog
```

---

# Platforms

MicroHs needs a C compiler (C99 or so) and not much else. The runtime works on 32 and 64 bit platforms, both little- and big-endian. The cell size is two words, so 8 bytes on 32 bit platforms (12 bytes if `Double` is enabled) and 16 bytes on 64 bit platforms.

The configurations in `src/runtime/` are:

| Directory  | Platform | Notes |
| ---------- | -------- | ----- |
| `unix`     | Linux, macOS, BSD, and other Unix-like systems | Full functionality. Tested with `gcc`, `clang`, and `tcc`. |
| `windows`  | Windows with MSVC (`cl`) | Build with `nmake -f Makefile.windows`.  32 and 64 bit. |
| `mingw`    | Windows with MinGW | |
| `micro`    | Generic micro-controller | No file system; the program is read from memory. |
| `stm32f4`  | STM32F4 micro-controllers | Example in `boards/STM32F407G-DISC1`. |
| `esp32`    | ESP32 micro-controllers | Example in `boards/ESP32-C3-DevKitM-1`. |
| `c64`      | Commodore 64, using `cc65` | Example in `boards/C64`.  Very limited. |

Also:
* **JavaScript/WASM**: using emscripten with the `emscripten` target. There is also a [version of MicroHs running in the browser](https://augustss.github.io/MicroHs/web-mhs/).
* The CI tests Linux (64 bit, and 32 bit x86), macOS, Windows (MSVC), and emscripten.

Requirements:
* Building and running `mhs`: a C compiler and `make` (`nmake` on Windows).  No Haskell compiler is needed.
* `mcabal` downloading packages: `curl` (or `wget`), `tar`, and `git` for `--git`.
* On small platforms, the compiler runs on a host and only the runtime and compiled program run on the target. You can turn off functionality (e.g., `WANT_STDIO`, `WANT_FLOAT64`) to make the runtime smaller.

---

# Contributing

Contributions are very welcome!  Bug reports, missing library functions, ported packages, and compiler improvements are all appreciated. Open an issue or a pull request at [github.com/augustss/MicroHs](https://github.com/augustss/MicroHs). See also the [AI policy](../AI-POLICY.md).

## Building
* `make` builds `bin/mhs`, `libexec/cpphs`, and `bin/mcabal` from the C files in `generated/`.
* `make bin/gmhs` builds the compiler with GHC, which is convenient while developing. The interactive mode only works in a compiler built by MicroHs, though.
* `make newmhs` (or `make newmhsz`, which compresses the combinators) rebuilds `bin/mhs` and `generated/mhs.c` to include changes to the compiler. It uses `bin/gmhs`, so it needs GHC.
* `make bootstrap` checks that the compiler can still compile itself.

### Changing the combinator format
The combinator file format has a version, which must be the same in `src/runtime/eval.c` (`VERSION`) and `src/MicroHs/ExpPrint.hs` (`combVersion`). Change it whenever existing combinator files would no longer work, e.g., when the data type encoding changes, or a primitive is removed or changes meaning. Then old files are rejected, instead of misbehaving.

After such a change all the combinator code in `generated/` must be regenerated, not just the compiler, i.e., also `cpphs.c`, `mcabal.c`, `install.c`, `tester.c`, and the `base` package, `base.pkg`. `make preparedist` does all of this. It needs GHC, a checkout of [MicroCabal](https://github.com/augustss/MicroCabal) next to the MicroHs directory, the `cpphs` sources (it fetches them as a git submodule), and emscripten (for `generated/mhseval.js`).

## Libraries
The libraries live in the `lib/` directory. Adding missing functions, instances, and types from the Report or from GHC's `base` is a welcome contribution. So are improvements to the bundled versions of packages that are heavily GHC specific, such as `array`, `bytestring`, and `text`.

## Tests
The test suite is in the `tests/` directory. To run it, do
* `make runtest` to use the GHC compiled compiler
* `make runtestmhs` to use the MicroHs compiled compiler
* `make runtestemscripten` to use the MicroHs compiled compiler targeting JavaScript
* `make everytest` to run everything, including bootstrapping

To add a test, create `MyTest.hs` and `MyTest.ref`, where the latter contains the expected output, and add a line `MyTest` to `tests/all.tests`. The file explains how to give input, expected error output, and compiler flags. Tests that check compiler error messages go in `tests/err.tests` in the same way, with the expected message in the `.ref` file.

## Measuring performance
* `make timecompile` times the compiler compiling itself, and prints the statistics from `+RTS -v`. Give a better timing command with `TIME`, e.g., `make timecompile TIME='/usr/bin/time -l'` on macOS.
* The `benchmarks/` directory has a set of benchmark programs, see its [README](../benchmarks/README.md).
* The number of reductions and allocated cells from `+RTS -v` are deterministic, but the number of reductions is not a good measure of speed, since different combinators do very different amounts of work. The number of instructions executed is a better measure, and it varies much less than the time. Get it with `/usr/bin/time -l` on macOS, `perf stat` on Linux, or by compiling the runtime with `WANT_KPERF`.
* Wall clock times vary between runs. When comparing two versions, run them alternately, several times.

## Adding a primitive
To add a new primitive, change `src/runtime/eval.c`:
* add a variant to `enum node_tag`, after `T_FIRST_REAL_TAG`
* add an entry to the `primops` table, mapping the name of the primitive to the tag
* implement the primitive by adding a `case` in `evali` (use the other primitives as a guide)

Then the primitive can be used with `_primitive "myPrimitive"`. The interactive mode reads its code the same way as the runtime, so the primitive works there too.

## Thank you
A big thanks goes to the people who have contributed to MicroHs: @amigalemming, @arossato, @benclifford, @claudeha, @dmjio, gay@disroot.org, @gergoerdi, @ikervagyok, @jmaessen, @juhp, @kolmodin, @konsumlamm, @liolin, @lortabac, @MaximilianAlgehed, @meooow25, @philderbeast, @rewbert, @sol, @Superstar64, @thielema, @thimc, @thma, @treeowl, @TristanCacqueray, @tvmaaren, @yobson.
