module Superstep.Id exposing
    ( Superstep(..), superstepZero, nextSuperstep, superstepToInt
    , GraphVersion(..), graphVersionToInt
    , ExecutionId(..), executionIdToString
    , CheckpointId(..), checkpointIdToString
    , EffectId(..), effectIdToString
    , InterruptId(..), interruptIdToString
    , ActivationId(..), activationIdToInt, rootActivation, nextActivationId
    , BranchId(..), branchIdToString, rootBranch, childBranch
    , GroupId, rootGroup
    , NodeInstanceId, instanceKey, instanceToString
    , TimerId(..), timerIdToString, deriveTimerKey
    , deriveEffectId, deriveCheckpointId, deriveInterruptId, deriveBarrierKey
    )

{-| Stable identifier types for the graph runtime.

Elm's `Dict` and `Set` require `comparable` keys, but application node
identifiers are opaque custom types. Every runtime collection is therefore
keyed by a `String` (or `Int`) derived here, using a caller-supplied
`nodeId -> String` key function (a "stable node key"). Deriving identifiers
deterministically — from execution id, instance, superstep and index — keeps
the engine pure (no clock, no randomness) and makes replay deterministic
(design invariant 15).

@docs Superstep, superstepZero, nextSuperstep, superstepToInt
@docs GraphVersion, graphVersionToInt
@docs ExecutionId, executionIdToString
@docs CheckpointId, checkpointIdToString
@docs EffectId, effectIdToString
@docs InterruptId, interruptIdToString
@docs ActivationId, activationIdToInt, rootActivation, nextActivationId
@docs BranchId, branchIdToString, rootBranch, childBranch
@docs GroupId, rootGroup
@docs NodeInstanceId, instanceKey, instanceToString
@docs TimerId, timerIdToString, deriveTimerKey
@docs deriveEffectId, deriveCheckpointId, deriveInterruptId, deriveBarrierKey

-}


{-| A Pregel superstep counter. All nodes scheduled in one superstep observe
the state committed at the end of the previous one.
-}
type Superstep
    = Superstep Int


{-| The first superstep, `Superstep 0`.
-}
superstepZero : Superstep
superstepZero =
    Superstep 0


{-| Advance to the next superstep.
-}
nextSuperstep : Superstep -> Superstep
nextSuperstep (Superstep n) =
    Superstep (n + 1)


{-| Unwrap a superstep to its underlying `Int`.
-}
superstepToInt : Superstep -> Int
superstepToInt (Superstep n) =
    n


{-| A monotonic version stamped on a `CompiledGraph`, used to reject resuming an
execution against an incompatible graph.
-}
type GraphVersion
    = GraphVersion Int


{-| Unwrap a graph version to its underlying `Int`.
-}
graphVersionToInt : GraphVersion -> Int
graphVersionToInt (GraphVersion n) =
    n


{-| The identifier of a single graph execution.
-}
type ExecutionId
    = ExecutionId String


{-| Unwrap an execution id to its `String` form.
-}
executionIdToString : ExecutionId -> String
executionIdToString (ExecutionId s) =
    s


{-| The identifier of a persisted checkpoint (one per committed superstep).
-}
type CheckpointId
    = CheckpointId String


{-| Unwrap a checkpoint id to its `String` form.
-}
checkpointIdToString : CheckpointId -> String
checkpointIdToString (CheckpointId s) =
    s


{-| The identifier of an effect request, doubling as its idempotency key.
-}
type EffectId
    = EffectId String


{-| Unwrap an effect id to its `String` form.
-}
effectIdToString : EffectId -> String
effectIdToString (EffectId s) =
    s


{-| A node-chosen identifier for a requested timer, scoped to the requesting
node instance (two instances may safely use the same `TimerId`).
-}
type TimerId
    = TimerId String


{-| Unwrap a timer id to its `String` form.
-}
timerIdToString : TimerId -> String
timerIdToString (TimerId s) =
    s


{-| The scheduler key (and host-facing token) for a pending timer: the owning
instance key, the node-chosen timer id, and the arming superstep. Including
the superstep makes each arming's token unique, so re-arming a timer
invalidates the token already sleeping at the host (its firing becomes
stale) instead of being delivered prematurely.
-}
deriveTimerKey : String -> TimerId -> Superstep -> String
deriveTimerKey instKey (TimerId t) (Superstep ss) =
    instKey ++ "|t:" ++ t ++ "@s" ++ String.fromInt ss


{-| The identifier of a human-in-the-loop interrupt awaiting resumption.
-}
type InterruptId
    = InterruptId String


{-| Unwrap an interrupt id to its `String` form.
-}
interruptIdToString : InterruptId -> String
interruptIdToString (InterruptId s) =
    s


{-| A monotonically increasing activation counter. A fresh activation id is
handed out every time a node is scheduled, so that repeated executions of the
same node id (in a loop, or via dynamic fan-out) remain distinguishable.
-}
type ActivationId
    = ActivationId Int


{-| Unwrap an activation id to its underlying `Int`.
-}
activationIdToInt : ActivationId -> Int
activationIdToInt (ActivationId n) =
    n


{-| The first activation id, `ActivationId 0`.
-}
rootActivation : ActivationId
rootActivation =
    ActivationId 0


{-| Hand out the next activation id.
-}
nextActivationId : ActivationId -> ActivationId
nextActivationId (ActivationId n) =
    ActivationId (n + 1)


{-| A branch identifier encodes the lineage path of an activation as a string,
e.g. `"root/plan.1/searchWeb.0"`. Join barriers are keyed by lineage so that a
join applies to the branches of a particular activation rather than to every
historical execution of those node ids.
-}
type BranchId
    = BranchId String


{-| Unwrap a branch id to its `String` lineage path.
-}
branchIdToString : BranchId -> String
branchIdToString (BranchId s) =
    s


{-| The lineage root, `BranchId "root"`.
-}
rootBranch : BranchId
rootBranch =
    BranchId "root"


{-| Extend a lineage with a child segment `<parentKey>.<index>`.
-}
childBranch : BranchId -> String -> Int -> BranchId
childBranch (BranchId parent) label index =
    BranchId (parent ++ "/" ++ label ++ "." ++ String.fromInt index)


{-| A fan-out group id groups all successor activations produced by one node
completion. Join barriers collect member completions by group.
-}
type alias GroupId =
    String


{-| The root fan-out group, `"root"`.
-}
rootGroup : GroupId
rootGroup =
    "root"


{-| A distinct invocation of a node. Dynamic fan-out produces several node
instances that share a node id but differ by activation and branch.
-}
type alias NodeInstanceId nodeId =
    { nodeId : nodeId
    , activation : ActivationId
    , branch : BranchId
    }


{-| A comparable key for a node instance, given a stable node-key function.
-}
instanceKey : (nodeId -> String) -> NodeInstanceId nodeId -> String
instanceKey nodeKey inst =
    nodeKey inst.nodeId
        ++ "#"
        ++ String.fromInt (activationIdToInt inst.activation)
        ++ "@"
        ++ branchIdToString inst.branch


{-| A short human-readable rendering of an instance (for traces / errors).
-}
instanceToString : (nodeId -> String) -> NodeInstanceId nodeId -> String
instanceToString nodeKey inst =
    nodeKey inst.nodeId
        ++ "#"
        ++ String.fromInt (activationIdToInt inst.activation)



-- DETERMINISTIC DERIVATION -------------------------------------------------


{-| Derive a stable effect id from its owning instance, superstep, the node's
logical effect index and the attempt number. This doubles as the idempotency
key described in the design (§16).
-}
deriveEffectId : ExecutionId -> String -> Superstep -> Int -> Int -> EffectId
deriveEffectId (ExecutionId exec) instKey superstep effectIndex attempt =
    EffectId
        (exec
            ++ ":s"
            ++ String.fromInt (superstepToInt superstep)
            ++ ":"
            ++ instKey
            ++ ":e"
            ++ String.fromInt effectIndex
            ++ ":a"
            ++ String.fromInt attempt
        )


{-| Derive the checkpoint id for a superstep of an execution.
-}
deriveCheckpointId : ExecutionId -> Superstep -> CheckpointId
deriveCheckpointId (ExecutionId exec) superstep =
    CheckpointId (exec ++ ":cp" ++ String.fromInt (superstepToInt superstep))


{-| Derive the interrupt id for an instance that suspends at a superstep.
-}
deriveInterruptId : ExecutionId -> String -> Superstep -> InterruptId
deriveInterruptId (ExecutionId exec) instKey superstep =
    InterruptId
        (exec ++ ":int:" ++ instKey ++ ":s" ++ String.fromInt (superstepToInt superstep))


{-| A barrier key identifies one join instance: the destination node together
with the fan-out group whose members it waits on.
-}
deriveBarrierKey : String -> GroupId -> String
deriveBarrierKey destKey group =
    destKey ++ "@" ++ group
