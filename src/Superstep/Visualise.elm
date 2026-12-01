module Superstep.Visualise exposing (mermaid, dot)

{-| A compiled graph's declared structure is data: its start rules, control
edges, joins and routes are values the graph holds. That is what lets this
module draw a graph without running it. It renders the declared structure as
diagram text, in Mermaid with `mermaid` and in Graphviz DOT with `dot`.

Only what is declared can be drawn. Each node appears once, labelled with its
node key, the string the graph's node-key function gives for its id, in the
order the nodes were added. `START` and `END` nodes stand for where the
execution begins and where a branch ends. Successors a handler asks for with
`Activate` or `Spawn` are chosen when the handler runs, so they are not drawn.

Predicates are functions and cannot be shown either. Every conditional start
rule and control edge is therefore drawn dashed, with a label naming its kind
instead of its condition:
`when` for a conditional start rule or a conditional fan-out, `otherwise` for
the fallback start rule, `branch` for an arm of a select group, `end` for a
terminal edge, and `branch end` for a select arm that ends the branch.
Unconditional edges are drawn solid and unlabelled.

A join is drawn as one edge from each of its sources to its destination,
labelled `join all`, `join any` or `join ≥n` after its join policy. Its failure
policy, remaining-branch policy and region are not drawn, so a region join looks
like an ordinary join over the same sources.

The two renderings draw the same things except routes: `mermaid` draws them and
`dot` does not. Neither escapes node keys, so a key containing a double quote
produces text that will not parse, and `mermaid` does not escape route labels
either. In `dot`, a node whose key is `START` or `END` merges with the built-in
node of that name.

@docs mermaid, dot

-}

import Superstep.Edge as Edge
    exposing
        ( EdgeDefinition(..)
        , JoinDefinition
        , JoinPolicy(..)
        , SelectArm(..)
        )
import Superstep exposing (CompiledGraph, StartRule(..))


{-| Returns a Mermaid `flowchart TD` (top-down) diagram of `graph`: its nodes,
start rules, control edges, joins and routes.

Joins are drawn as thick arrows. Each route is a dashed arrow from a single
`EVENTS` node to the route's target, labelled with the route's own label.

Mermaid restricts what an identifier may contain, so each node is identified by
`n_` followed by its node key with every character other than an ASCII letter or
digit replaced by `_`, and is labelled with the key itself. Two keys that differ
only in such characters, such as `a-b` and `a_b`, get the same identifier and
are drawn as one node.

-}
mermaid : CompiledGraph nodeId state update event effect -> String
mermaid graph =
    let
        nodeKey =
            Superstep.graphNodeKey graph

        nodeLines =
            Superstep.nodeOrder graph
                |> List.map (\id -> "    " ++ ident (nodeKey id) ++ "[\"" ++ nodeKey id ++ "\"]")

        startLines =
            Superstep.startRules graph
                |> List.map
                    (\rule ->
                        case rule of
                            StartAlways n ->
                                "    START(((START))) --> " ++ ident (nodeKey n)

                            StartWhen _ n ->
                                "    START(((START))) -.->|when| " ++ ident (nodeKey n)

                            StartOtherwise n ->
                                "    START(((START))) -.->|otherwise| " ++ ident (nodeKey n)
                    )

        edgeLines =
            List.concatMap (mermaidEdge nodeKey) (Superstep.allEdges graph)

        joinLines =
            List.concatMap (mermaidJoin nodeKey) (Superstep.allJoins graph)

        routeLines =
            Superstep.allRoutes graph
                |> List.map
                    (\r ->
                        "    EVENTS([events]) -.->|" ++ r.label ++ "| " ++ ident (nodeKey r.target)
                    )
    in
    String.join "\n"
        (("flowchart TD" :: nodeLines)
            ++ ("    END(((END)))" :: startLines)
            ++ edgeLines
            ++ joinLines
            ++ routeLines
        )


{-| Returns the Mermaid lines for one control edge: one line for most edges,
and one per arm for a select group.
-}
mermaidEdge : (nodeId -> String) -> EdgeDefinition nodeId state -> List String
mermaidEdge nodeKey edge =
    case edge of
        DirectEdge from to ->
            [ "    " ++ ident (nodeKey from) ++ " --> " ++ ident (nodeKey to) ]

        FanOutWhen from _ to ->
            [ "    " ++ ident (nodeKey from) ++ " -.->|when| " ++ ident (nodeKey to) ]

        Terminal from _ ->
            [ "    " ++ ident (nodeKey from) ++ " -.->|end| END" ]

        SelectGroup from arms ->
            List.map
                (\arm ->
                    case arm of
                        ArmTo _ to ->
                            "    " ++ ident (nodeKey from) ++ " -.->|branch| " ++ ident (nodeKey to)

                        ArmEnd _ ->
                            "    " ++ ident (nodeKey from) ++ " -.->|branch end| END"
                )
                arms


{-| Returns the Mermaid lines for one join, a thick labelled arrow from each
source to the destination.
-}
mermaidJoin : (nodeId -> String) -> JoinDefinition nodeId -> List String
mermaidJoin nodeKey join =
    let
        dest =
            ident (nodeKey (Edge.joinDestination join))

        label =
            "join " ++ policyLabel (Edge.joinPolicy join)
    in
    Edge.joinSources join
        |> List.map (\src -> "    " ++ ident (nodeKey src) ++ " ==>|" ++ label ++ "| " ++ dest)


{-| Returns a Graphviz DOT digraph of `graph`: its nodes, start rules, control
edges and joins. Routes are not drawn.

Nodes are boxes identified by their quoted node keys, `START` is a circle and
`END` a double circle. Join edges are blue.

-}
dot : CompiledGraph nodeId state update event effect -> String
dot graph =
    let
        nodeKey =
            Superstep.graphNodeKey graph

        nodeLines =
            Superstep.nodeOrder graph
                |> List.map (\id -> "  " ++ quote (nodeKey id) ++ " [shape=box];")

        startLines =
            Superstep.startRules graph
                |> List.map
                    (\rule ->
                        case rule of
                            StartAlways n ->
                                "  \"START\" -> " ++ quote (nodeKey n) ++ ";"

                            StartWhen _ n ->
                                "  \"START\" -> " ++ quote (nodeKey n) ++ " [style=dashed,label=\"when\"];"

                            StartOtherwise n ->
                                "  \"START\" -> " ++ quote (nodeKey n) ++ " [style=dashed,label=\"otherwise\"];"
                    )

        edgeLines =
            List.concatMap (dotEdge nodeKey) (Superstep.allEdges graph)

        joinLines =
            List.concatMap (dotJoin nodeKey) (Superstep.allJoins graph)
    in
    String.join "\n"
        ([ "digraph graph_ {"
         , "  rankdir=TB;"
         , "  \"START\" [shape=circle];"
         , "  \"END\" [shape=doublecircle];"
         ]
            ++ nodeLines
            ++ startLines
            ++ edgeLines
            ++ joinLines
            ++ [ "}" ]
        )


{-| Returns the DOT lines for one control edge: one line for most edges, and one
per arm for a select group.
-}
dotEdge : (nodeId -> String) -> EdgeDefinition nodeId state -> List String
dotEdge nodeKey edge =
    case edge of
        DirectEdge from to ->
            [ "  " ++ quote (nodeKey from) ++ " -> " ++ quote (nodeKey to) ++ ";" ]

        FanOutWhen from _ to ->
            [ "  " ++ quote (nodeKey from) ++ " -> " ++ quote (nodeKey to) ++ " [style=dashed,label=\"when\"];" ]

        Terminal from _ ->
            [ "  " ++ quote (nodeKey from) ++ " -> \"END\" [style=dashed,label=\"end\"];" ]

        SelectGroup from arms ->
            List.map
                (\arm ->
                    case arm of
                        ArmTo _ to ->
                            "  " ++ quote (nodeKey from) ++ " -> " ++ quote (nodeKey to) ++ " [style=dashed,label=\"branch\"];"

                        ArmEnd _ ->
                            "  " ++ quote (nodeKey from) ++ " -> \"END\" [style=dashed,label=\"branch end\"];"
                )
                arms


{-| Returns the DOT lines for one join, a blue labelled edge from each source to
the destination.
-}
dotJoin : (nodeId -> String) -> JoinDefinition nodeId -> List String
dotJoin nodeKey join =
    let
        dest =
            quote (nodeKey (Edge.joinDestination join))

        label =
            "join " ++ policyLabel (Edge.joinPolicy join)
    in
    Edge.joinSources join
        |> List.map
            (\src -> "  " ++ quote (nodeKey src) ++ " -> " ++ dest ++ " [color=blue,label=\"" ++ label ++ "\"];")


{-| Returns the short name of a join policy used in join labels: `all`, `any`,
or `≥` followed by the count.
-}
policyLabel : JoinPolicy -> String
policyLabel policy =
    case policy of
        AllCompleted ->
            "all"

        AnyCompleted ->
            "any"

        AtLeast n ->
            "≥" ++ String.fromInt n


{-| Returns the Mermaid identifier for the node whose key is `key`: `n_`
followed by `key` with every character other than an ASCII letter or digit
replaced by `_`. The prefix keeps a node from clashing with `START`, `END` and
`EVENTS`. Distinct keys can give the same identifier.
-}
ident : String -> String
ident key =
    String.toList key
        |> List.map
            (\c ->
                if Char.isAlphaNum c then
                    c

                else
                    '_'
            )
        |> String.fromList
        |> (\s -> "n_" ++ s)


{-| Returns `s` in double quotes, as a DOT identifier. Quotes and backslashes
inside `s` are not escaped.
-}
quote : String -> String
quote s =
    "\"" ++ s ++ "\""
