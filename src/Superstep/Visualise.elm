module Superstep.Visualise exposing (mermaid, dot)

{-| Render a compiled graph's topology, exploiting the fact that routing is
explicit, inspectable data rather than logic hidden inside node functions
(design §2.3, §24). Predicates are functions and cannot be shown, so
conditional edges are drawn dashed and labelled generically.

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


{-| A Mermaid `flowchart TD` describing nodes, edges, branches and joins.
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


{-| A Graphviz DOT digraph of the same topology.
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


policyLabel : JoinPolicy -> String
policyLabel policy =
    case policy of
        AllCompleted ->
            "all"

        AnyCompleted ->
            "any"

        AtLeast n ->
            "≥" ++ String.fromInt n


{-| Sanitise a node key into a valid Mermaid identifier.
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


quote : String -> String
quote s =
    "\"" ++ s ++ "\""
