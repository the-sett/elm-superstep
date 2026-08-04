module Superstep.Existential exposing (impl, add, wrap, map, init)

{-| Combinators for building object-oriented style interfaces with hidden
(existential) representation types.

Vendored from the `elm-oo-style` demo (`src/elm/Existential.elm`), with thanks.

An *interface* is a record of functions sealed in an opaque type. Each
implementation supplies its methods over its own private representation type
`rep`, plus an initial `rep` value; `init` ties the fixpoint so that methods
which update state can re-seal the new representation via
`raise : rep -> sealed`. Because `rep` appears only in the constructor spec —
never in the interface — it is existentially hidden: once sealed, the only
things that can ever be learned about a value are what the interface record
exposes.

Build an interface constructor as a pipeline:

    chatModel : ChatModelCons rep -> rep -> ChatModel
    chatModel cons =
        E.impl ChatModelIF
            |> E.add (\rep request -> cons.call request rep)
            |> E.add cons.identity
            |> E.wrap (\raise rep m -> cons.withModel m rep |> raise)
            |> E.map ChatModel
            |> E.init (\raise rep -> raise rep)

  - `add` supplies a method that only *reads* the representation;
  - `wrap` supplies a method that produces a new representation and re-seals
    it with `raise`;
  - `map` applies the final opaque-type constructor;
  - `init` closes the loop.

@docs impl, add, wrap, map, init

-}


{-| Start a pipeline from the interface record constructor. Fields are then
filled in declaration order by `add`/`wrap`.
-}
impl : t -> (raise -> rep -> t)
impl constructor =
    \_ _ -> constructor


{-| Fill the next interface field with a method that both reads the
representation and needs `raise` to re-seal an updated representation.
-}
wrap : (raise -> rep -> t) -> (raise -> rep -> (t -> q)) -> (raise -> rep -> q)
wrap method pipeline raise rep =
    method raise rep |> pipeline raise rep


{-| Fill the next interface field with a method that only reads the
representation.
-}
add : (rep -> t) -> (raise -> rep -> (t -> q)) -> (raise -> rep -> q)
add method pipeline raise rep =
    method rep |> pipeline raise rep


{-| Transform the completed interface record — typically applying the opaque
type's constructor.
-}
map : (a -> b) -> (raise -> rep -> a) -> (raise -> rep -> b)
map op pipeline raise rep =
    pipeline raise rep |> op


{-| Tie the fixpoint: produce the function that seals a representation into
the interface type.
-}
init : ((rep -> sealed) -> flags -> output) -> ((rep -> sealed) -> rep -> sealed) -> flags -> output
init initRep pipeline flags =
    let
        raise : rep -> sealed
        raise rep =
            pipeline raise rep
    in
    initRep raise flags
