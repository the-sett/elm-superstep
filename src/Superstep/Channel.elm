module Superstep.Channel exposing
    ( ChannelId
    , StateConflict(..), conflictToString
    , Registry, custom
    , channelOf, combineWrites, applyUpdate
    , requireExactlyOne, lastWins, firstWins, foldWrites
    )

{-| Several nodes can write to the same part of the application's state at the
same moment, and this module is how an application says what happens when they
do.

The engine runs a graph in _supersteps_. In each one, a batch of nodes runs
against the same state, the one the previous superstep committed, so none of
them sees what the others write. What a node writes is an _update_, a value of
the application's `update` type describing a change to part of the state. Each
update belongs to a _channel_, a name for one part of the state. Updates on
different channels are combined independently. Updates on the same channel must
be reduced to one before they can be applied, and only the application knows
how: two additions to a list can be joined, but two different answers to one
question can only be chosen between or refused.

A `Registry` holds the three functions that decide this for one application.
The first says which channel an update belongs to. The second _combines_ every
update written to one channel into a single update. The third _applies_ one
combined update to the state. Combining and applying may each refuse, with a
`StateConflict`.

The engine commits a batch of updates in three steps. It groups the updates by
channel, keeping each group in _canonical order_: sorted by the key of the node
that wrote them, then, for several instances of one node, by the order those
instances were scheduled in, and then by position in the instance's own list of
updates. It combines each group into one update. It then applies the combined
updates to the state one channel at a time, in ascending string order of
channel name, each seeing the state left by the one before. A conflict from any
channel stops the commit, and the engine reports an error instead of committing
any of the batch. Updates handed to `Superstep.Runtime.fork` are grouped,
combined and applied in the same way, and a conflict there likewise changes no
state. Two things differ: each group keeps the order the caller gave the
updates in rather than canonical order, and no superstep is committed.


# Channels

@docs ChannelId


# Conflicts

@docs StateConflict, conflictToString


# Registries

A registry is built with `custom`, and its three functions are read back with
the accessors.

@docs Registry, custom
@docs channelOf, combineWrites, applyUpdate


# Common combining strategies

Only `requireExactlyOne` has the type `custom` asks for as `combine`. The other
three take no channel, and `foldWrites` returns no `Result`, so they are used
inside a `combine` function rather than as one.

@docs requireExactlyOne, lastWins, firstWins, foldWrites

-}


{-| The name of a channel, one part of the application's state that updates are
grouped by.

This is a name for `String`, not a new type. Any string is accepted, and nothing
checks that it names a part of the state: a channel is whatever a registry's
`channelOf` returns for some update. Channels are applied in ascending string
order, so the names decide which channel's apply sees the result of another's.

-}
type alias ChannelId =
    String


{-| A refusal, by a registry's combine or apply function, to produce the next
state. Each constructor carries the channel concerned and a description of the
problem.

`ConflictingWrites` says that the writes to a channel cannot be combined.
`requireExactlyOne` produces it when a channel receives more than one write.

`ApplyFailed` says that a combined update could not be applied to the state.

The engine treats the two alike: either one stops the commit. They differ only
in the message `conflictToString` builds.

-}
type StateConflict
    = ConflictingWrites ChannelId String
    | ApplyFailed ChannelId String


{-| Returns a message naming the channel, what kind of conflict it is, and the
conflict's description.
-}
conflictToString : StateConflict -> String
conflictToString conflict =
    case conflict of
        ConflictingWrites channel detail ->
            "conflicting writes on channel '" ++ channel ++ "': " ++ detail

        ApplyFailed channel detail ->
            "failed to apply channel '" ++ channel ++ "': " ++ detail


{-| An application's rules for merging the updates that nodes write in one
superstep: which channel each update belongs to, how the updates on one channel
become one, and how that one is applied to the state.

The only way to make a registry is `custom`, and the only things that can be
read from one are its three functions, through `channelOf`, `combineWrites` and
`applyUpdate`. In particular the channels an application uses cannot be listed,
because a channel exists only as a value that `channelOf` returns.

-}
type Registry state update
    = Registry
        { channelOf : update -> ChannelId
        , combine : ChannelId -> update -> List update -> Result StateConflict update
        , apply : update -> state -> Result StateConflict state
        }


{-| Builds a `Registry` from its three functions.

`channelOf` names the channel an update belongs to.

`combine` is given a channel and every update written to it in one commit, in
canonical order when the engine commits a superstep and in the caller's order
under `Superstep.Runtime.fork`, split into the first and the rest so that the
group is never empty. It returns the single update that stands for them all.
It is called for each channel written in a commit, in channel order, until
`combine` or `apply` returns an error. That includes a channel written only
once, when the rest is empty.

`apply` applies one combined update to the state.

A `StateConflict` from `combine` or `apply` stops the whole commit.

-}
custom :
    { channelOf : update -> ChannelId
    , combine : ChannelId -> update -> List update -> Result StateConflict update
    , apply : update -> state -> Result StateConflict state
    }
    -> Registry state update
custom =
    Registry


{-| Returns the channel that the registry assigns to an update.
-}
channelOf : Registry state update -> update -> ChannelId
channelOf (Registry r) =
    r.channelOf


{-| Combines the updates written to one channel into a single update, using the
registry's combine function, or returns the conflict it reports. The updates
are given as the first and the rest, so the group is never empty.
-}
combineWrites :
    Registry state update
    -> ChannelId
    -> update
    -> List update
    -> Result StateConflict update
combineWrites (Registry r) =
    r.combine


{-| Applies one combined update to a state, using the registry's apply
function, or returns the conflict it reports.
-}
applyUpdate :
    Registry state update
    -> update
    -> state
    -> Result StateConflict state
applyUpdate (Registry r) =
    r.apply



-- COMMON COMBINING STRATEGIES ----------------------------------------------


{-| Returns the only update written to a channel, or a `ConflictingWrites` on
`channel` counting the writes if there is more than one.

This is the rule for a _singleton channel_, one whose writes have no sensible
merge. A second write is reported instead of one of the two being kept and the
other silently lost. Its type is the one `custom` asks for as `combine`, so it
can be passed as `combine` directly.

-}
requireExactlyOne : ChannelId -> update -> List update -> Result StateConflict update
requireExactlyOne channel head tail =
    case tail of
        [] ->
            Ok head

        _ ->
            Err
                (ConflictingWrites channel
                    (String.fromInt (1 + List.length tail)
                        ++ " concurrent writes to a singleton channel"
                    )
                )


{-| Returns the last of a group of updates and discards the rest. It never
fails.

When the engine commits a superstep, the update kept is the last in canonical
order: by node key, then scheduling order, then position in the instance's own
list of updates. Under `Superstep.Runtime.fork` it is the last the caller gave.
Nothing about when it was written enters into it.

-}
lastWins : update -> List update -> Result StateConflict update
lastWins head tail =
    case List.reverse tail of
        [] ->
            Ok head

        last :: _ ->
            Ok last


{-| Returns the first of a group of updates and discards the rest. It never
fails.

When the engine commits a superstep, the update kept is the first in canonical
order: by node key, then scheduling order, then position in the instance's own
list of updates. Under `Superstep.Runtime.fork` it is the first the caller gave.
Nothing about when it was written enters into it.

-}
firstWins : update -> List update -> Result StateConflict update
firstWins head _ =
    Ok head


{-| Returns the result of folding every update in a group, first to last, into
`acc` with `step`.

This is for a channel whose writes merge, such as additions to one collection.
The result is the accumulator itself, so a `combine` built on it must turn the
accumulator into an update and wrap it in `Ok`.

-}
foldWrites : (update -> acc -> acc) -> acc -> update -> List update -> acc
foldWrites step acc head tail =
    List.foldl step (step head acc) tail
