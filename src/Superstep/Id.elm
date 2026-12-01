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

{-| The identifiers that a run of a graph keys its records by, and the rules
that build them.

A run has to tell apart many things of the same kind: the executions of a
graph, the supersteps within one execution, the separate invocations of one
node, and the effects, timers and interrupts each invocation asks for.

Some of these identifiers are chosen outside this module. Whoever starts an
execution chooses its execution id, a node chooses the ids of the timers it
asks for, whoever writes a graph chooses its version, and `Superstep.Runtime`
numbers activations with a counter of its own. Others are _derived_: this
module builds them out of values the run already has. The derived ones are the
effect, checkpoint and interrupt ids, the timer tokens, the barrier keys and the
instance keys. Branch ids and group ids, apart from `rootBranch` and
`rootGroup`, are also built from other ids: a branch id by `childBranch` from
its parent's branch id, and a group id from an instance key. Two concerns shape
these identifiers.

The first concern is that Elm's `Dict` and `Set` accept only `comparable` keys.
Most identifiers here wrap a `String` or an `Int` in a custom type, which is
not comparable, and the engine keys its records by the `String` or `Int` that
the functions here return for them. The nodes of a graph are named by the
application's own `nodeId` type, which is usually a custom type and so not
comparable. Everything here that needs a node
therefore takes a _node-key function_, `nodeId -> String`, and uses the _node
key_ it returns. Keys built for the same node agree only if the
same node-key function is used every time, and nothing checks that it is.

The second concern is replay. Each derived identifier is built only from other
identifiers, the superstep, an attempt number and positions in lists, and never
from a clock or a random source. The same values therefore always give the same
derived identifier, including when a run is replayed.

A few terms are needed to read the rest.

A _superstep_ is one step of an execution, in which a batch of node
invocations react to the same state and their updates are committed together.
Supersteps are numbered from zero.

An _activation_ is one scheduled invocation of a node, and its _activation id_
is the number that tells it apart from every other activation in the
execution. The _branch_ of an activation is its lineage: the path of
scheduling steps that led to it. A _node instance_ is an activation's full
identity, made of the node id, the activation id and the branch, and its
_instance key_ is the comparable string that effect, timer and interrupt ids
are built on.

A failed activation can be retried. Its _attempt number_ is 1 for the first
try, and one higher on each retry.

A node instance can ask for a timer. The timer's _token_ is the string the host
hands back when the timer fires, and `deriveTimerKey` builds it.

A _join_ waits for some or all of the instances of its source nodes to complete
before scheduling its destination node. Which ones it waits for is set by the
join's policy, and its failure policy can act otherwise when a source fails.

A _reaction_ is what a node's handler returns for one event, and one instance
can react many times. A reaction that schedules two or more successors opens a
_fan-out group_, named by the reacting instance's instance key. A reaction that
schedules a single successor passes the reacting instance's group on to it. A
join keeps one _barrier_ per group, its running state within that group, and
counts there only the instances of its own source nodes.

None of the custom types here is opaque. Every constructor is exposed, so any
code can build an identifier in any format, and the compiler does not insist
on the formats the functions below produce.


## Counters and versions

@docs Superstep, superstepZero, nextSuperstep, superstepToInt
@docs GraphVersion, graphVersionToInt


## Identifiers of an execution and what it records

@docs ExecutionId, executionIdToString
@docs CheckpointId, checkpointIdToString
@docs EffectId, effectIdToString
@docs InterruptId, interruptIdToString


## Node instances

@docs ActivationId, activationIdToInt, rootActivation, nextActivationId
@docs BranchId, branchIdToString, rootBranch, childBranch
@docs GroupId, rootGroup
@docs NodeInstanceId, instanceKey, instanceToString


## Timers

@docs TimerId, timerIdToString, deriveTimerKey


## Derived identifiers

@docs deriveEffectId, deriveCheckpointId, deriveInterruptId, deriveBarrierKey

-}


{-| The number of a superstep within one execution.

Superstep 0 is the state an execution begins in, before anything has been
committed, and each commit moves it on by one.

-}
type Superstep
    = Superstep Int


{-| The superstep an execution begins at, before its first commit.
-}
superstepZero : Superstep
superstepZero =
    Superstep 0


{-| Returns the superstep after the given one.
-}
nextSuperstep : Superstep -> Superstep
nextSuperstep (Superstep n) =
    Superstep (n + 1)


{-| Returns the number of a superstep.
-}
superstepToInt : Superstep -> Int
superstepToInt (Superstep n) =
    n


{-| The version number of a graph, chosen by whoever writes the graph.

An execution records the version of the graph it was started with, so that it
can be refused when it is later resumed against a graph with a different
version number. A graph that has changed but kept its version number is not
caught this way. Versions are
compared only for equality. Nothing requires a new version to be larger than
the one before it.

-}
type GraphVersion
    = GraphVersion Int


{-| Returns the version number.
-}
graphVersionToInt : GraphVersion -> Int
graphVersionToInt (GraphVersion n) =
    n


{-| The identifier of one execution, a single run of a graph from its start.

It is chosen by whoever starts the execution, and every effect, checkpoint and
interrupt id derived for the execution begins with it. Nothing here makes it
unique. Two executions given the same id derive the same checkpoint id for each
superstep, so their identifiers can collide.

-}
type ExecutionId
    = ExecutionId String


{-| Returns the execution id as a string.
-}
executionIdToString : ExecutionId -> String
executionIdToString (ExecutionId s) =
    s


{-| The identifier of the state an execution committed at one superstep.
`deriveCheckpointId` builds it as `<execution id>:cp<superstep>`.
-}
type CheckpointId
    = CheckpointId String


{-| Returns the checkpoint id as a string.
-}
checkpointIdToString : CheckpointId -> String
checkpointIdToString (CheckpointId s) =
    s


{-| The identifier of one effect requested by a node instance.

It is also the effect's _idempotency key_, the value by which a request that is
carried out twice can be recognised as the same request. Because
`deriveEffectId` derives it from the request's position in the run, the same
request always has the same id, including when the run is replayed.

-}
type EffectId
    = EffectId String


{-| Returns the effect id as a string.
-}
effectIdToString : EffectId -> String
effectIdToString (EffectId s) =
    s


{-| The name a node instance gives to a timer it requests.

The node chooses it, and it is unique only within the requesting instance: two
instances may use the same `TimerId` for different timers. `deriveTimerKey`
combines it with the instance key to identify one timer within the execution.

-}
type TimerId
    = TimerId String


{-| Returns the timer id as a string.
-}
timerIdToString : TimerId -> String
timerIdToString (TimerId s) =
    s


{-| Returns the token for a timer armed by a node instance, given the instance
key, the node's own timer id and the superstep in which it is armed:
`<instance key>|t:<timer id>@s<superstep>`.

Because the superstep is part of the token, a timer that is armed again in a
later superstep gets a new token, and a firing of the earlier token can be told
apart from it. The same timer id armed twice by one instance within one
superstep gets the same token both times.

-}
deriveTimerKey : String -> TimerId -> Superstep -> String
deriveTimerKey instKey (TimerId t) (Superstep ss) =
    instKey ++ "|t:" ++ t ++ "@s" ++ String.fromInt ss


{-| The identifier of an interrupt, which is the record of a node instance that
has suspended itself until a value is supplied to resume it.
`deriveInterruptId` builds it.
-}
type InterruptId
    = InterruptId String


{-| Returns the interrupt id as a string.
-}
interruptIdToString : InterruptId -> String
interruptIdToString (InterruptId s) =
    s


{-| The number that tells one activation apart from every other activation in
an execution.

A node that runs more than once, in a loop or because several instances of it
are fanned out, has a different activation id each time. A retry of a failed
activation keeps its activation id; only its attempt number changes. These
rules are applied by `Superstep.Runtime`, which assigns activation ids from a
counter of its own.

-}
type ActivationId
    = ActivationId Int


{-| Returns the activation id as a number.
-}
activationIdToInt : ActivationId -> Int
activationIdToInt (ActivationId n) =
    n


{-| The activation id of the first activation scheduled in an execution.
-}
rootActivation : ActivationId
rootActivation =
    ActivationId 0


{-| Returns the activation id after the given one.
-}
nextActivationId : ActivationId -> ActivationId
nextActivationId (ActivationId n) =
    ActivationId (n + 1)


{-| The lineage of a node instance: the path of scheduling steps that led to
it, as a string such as `"root/plan.1/searchWeb.0"`.

Each step is `/<label>.<index>`, added by `childBranch`, where the label
normally names the node scheduled and the index is its position among the
successors scheduled together with it. Two sibling instances of one node
scheduled by the same reaction differ in the index, and instances reached by
different paths differ earlier in the path. Siblings scheduled by separate
reactions of the same parent can have the same lineage, and are then told apart
only by their activation ids. A lineage begins with `rootBranch` or with
whatever `BranchId` is given to `childBranch` as the parent.

-}
type BranchId
    = BranchId String


{-| Returns the lineage as a string.
-}
branchIdToString : BranchId -> String
branchIdToString (BranchId s) =
    s


{-| The lineage that the branches of an execution's starting instances extend.

`Superstep.Runtime` gives each of those instances `childBranch rootBranch` with
its node key and its position among the start nodes, as in `"root/plan.0"`, so
`rootBranch` itself is the lineage of none of them.

-}
rootBranch : BranchId
rootBranch =
    BranchId "root"


{-| Returns the lineage of a child scheduled from `parent`: the parent's
lineage followed by `/<label>.<index>`. `label` names the child, and `index`
tells apart children scheduled together.
-}
childBranch : BranchId -> String -> Int -> BranchId
childBranch (BranchId parent) label index =
    BranchId (parent ++ "/" ++ label ++ "." ++ String.fromInt index)


{-| The name of a fan-out group.

`Superstep.Runtime` applies two rules. A reaction that schedules two or more
successors at once opens a group, named by the reacting instance's instance
key. A reaction that schedules one successor passes the reacting instance's
group on to it. An instance that fans out in several reactions therefore names
each of those groups by the same key, so they are one group. A join keeps one
barrier per group, and counts there only the instances of its own source nodes.

This is a name for `String`, not a new type. Any `String` is accepted where a
`GroupId` is expected.

-}
type alias GroupId =
    String


{-| The fan-out group of instances that no fan-out produced, such as those an
execution starts with.
-}
rootGroup : GroupId
rootGroup =
    "root"


{-| The identity of one invocation of a node: which node, which activation, and
which lineage.

A fan-out can produce several instances of one node at the same time. They
share `nodeId` and differ in `activation` and `branch`. The record holds the
application's `nodeId`, so it is not `comparable`; `instanceKey` gives the
string that is.

-}
type alias NodeInstanceId nodeId =
    { nodeId : nodeId
    , activation : ActivationId
    , branch : BranchId
    }


{-| Returns the instance key of a node instance,
`<node key>#<activation id>@<branch>`, using `nodeKey` to turn the node id into
a string.
-}
instanceKey : (nodeId -> String) -> NodeInstanceId nodeId -> String
instanceKey nodeKey inst =
    nodeKey inst.nodeId
        ++ "#"
        ++ String.fromInt (activationIdToInt inst.activation)
        ++ "@"
        ++ branchIdToString inst.branch


{-| Returns a short readable name for a node instance, `<node key>#<activation id>`,
using `nodeKey` to turn the node id into a string. It leaves out the branch,
which `instanceKey` includes.
-}
instanceToString : (nodeId -> String) -> NodeInstanceId nodeId -> String
instanceToString nodeKey inst =
    nodeKey inst.nodeId
        ++ "#"
        ++ String.fromInt (activationIdToInt inst.activation)



-- DETERMINISTIC DERIVATION -------------------------------------------------


{-| Returns the id of an effect,
`<execution id>:s<superstep>:<instance key>:e<effectIndex>:a<attempt>`.

`instKey` is the instance key of the instance requesting the effect,
`superstep` the superstep in which it is requested, `effectIndex` its position
among the effects of one reaction, and `attempt` the attempt number of the
requesting activation.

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


{-| Returns the id of the checkpoint for `superstep` of an execution,
`<execution id>:cp<superstep>`.
-}
deriveCheckpointId : ExecutionId -> Superstep -> CheckpointId
deriveCheckpointId (ExecutionId exec) superstep =
    CheckpointId (exec ++ ":cp" ++ String.fromInt (superstepToInt superstep))


{-| Returns the id of the interrupt raised when the instance whose instance key
is `instKey` suspends at `superstep`,
`<execution id>:int:<instance key>:s<superstep>`.
-}
deriveInterruptId : ExecutionId -> String -> Superstep -> InterruptId
deriveInterruptId (ExecutionId exec) instKey superstep =
    InterruptId
        (exec ++ ":int:" ++ instKey ++ ":s" ++ String.fromInt (superstepToInt superstep))


{-| Returns the key of the barrier for one join within fan-out group `group`,
the two joined as `<join>@<group>`.

The same join reached by two separate fan-outs therefore has two barriers. The
first argument must identify the join on its own. The engine passes the join's
destination key together with its sorted source keys, because a destination
key alone does not identify a join when two joins share a destination.

-}
deriveBarrierKey : String -> GroupId -> String
deriveBarrierKey destKey group =
    destKey ++ "@" ++ group
