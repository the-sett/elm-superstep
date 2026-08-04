module Superstep.Channel exposing
    ( ChannelId
    , StateConflict(..), conflictToString
    , Registry, custom
    , channelOf, combineWrites, applyUpdate
    , requireExactlyOne, lastWins, firstWins, foldWrites
    )

{-| Reducers merge the partial updates produced by nodes in one superstep.

The Pregel model reads a single committed state snapshot per superstep and
collects every node's writes. Before routing, those writes are grouped by
**channel** and combined deterministically, then applied to the previous
state. This module defines the registry that an application supplies and the
common combining strategies.

Process (design §9.1):

1.  collect every node's updates;
2.  group updates by channel;
3.  combine writes within each channel into a single update;
4.  apply one combined update per channel to the previous state;
5.  produce the committed state for the next superstep.

@docs ChannelId
@docs StateConflict, conflictToString
@docs Registry, custom
@docs channelOf, combineWrites, applyUpdate
@docs requireExactlyOne, lastWins, firstWins, foldWrites

-}


{-| Channels partition the update space. Writes to the same channel combine;
writes to different channels are independent.
-}
type alias ChannelId =
    String


{-| A reducer can reject a combination (e.g. two concurrent writes to a
singleton channel) or fail to apply.
-}
type StateConflict
    = ConflictingWrites ChannelId String
    | ApplyFailed ChannelId String


{-| Render a `StateConflict` as a human-readable message.
-}
conflictToString : StateConflict -> String
conflictToString conflict =
    case conflict of
        ConflictingWrites channel detail ->
            "conflicting writes on channel '" ++ channel ++ "': " ++ detail

        ApplyFailed channel detail ->
            "failed to apply channel '" ++ channel ++ "': " ++ detail


{-| The reducer registry an application supplies to the graph.

  - `channelOf` maps each update to the channel it writes.
  - `combine` merges a non-empty group of writes (head + tail) to one update.
  - `apply` folds a single combined update into the state.

-}
type Registry state update
    = Registry
        { channelOf : update -> ChannelId
        , combine : ChannelId -> update -> List update -> Result StateConflict update
        , apply : update -> state -> Result StateConflict state
        }


{-| Build a `Registry` from its `channelOf` / `combine` / `apply`
functions.
-}
custom :
    { channelOf : update -> ChannelId
    , combine : ChannelId -> update -> List update -> Result StateConflict update
    , apply : update -> state -> Result StateConflict state
    }
    -> Registry state update
custom =
    Registry


{-| The registry's channel-of function: which channel an update writes to.
-}
channelOf : Registry state update -> update -> ChannelId
channelOf (Registry r) =
    r.channelOf


{-| The registry's combine function: merge a non-empty group of writes (head +
tail) on one channel into a single update.
-}
combineWrites :
    Registry state update
    -> ChannelId
    -> update
    -> List update
    -> Result StateConflict update
combineWrites (Registry r) =
    r.combine


{-| The registry's apply function: fold one combined update into the state.
-}
applyUpdate :
    Registry state update
    -> update
    -> state
    -> Result StateConflict state
applyUpdate (Registry r) =
    r.apply



-- COMMON COMBINING STRATEGIES ----------------------------------------------


{-| A singleton channel: accept exactly one write per superstep, otherwise a
conflict. Use for fields where concurrent writes have no defined merge.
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


{-| Last write wins, in canonical scheduling order.
-}
lastWins : update -> List update -> Result StateConflict update
lastWins head tail =
    case List.reverse tail of
        [] ->
            Ok head

        last :: _ ->
            Ok last


{-| First write wins, in canonical scheduling order.
-}
firstWins : update -> List update -> Result StateConflict update
firstWins head _ =
    Ok head


{-| Fold a group of writes with an application merge function, e.g. to build a
combined append/union update.
-}
foldWrites : (update -> acc -> acc) -> acc -> update -> List update -> acc
foldWrites step acc head tail =
    List.foldl step (step head acc) tail
