module Main exposing (main)

import Browser
import Html exposing (Html)
import Html.Events
import List.Extra
import Random exposing (Seed)
import Random.Extra
import Set


type alias Model =
    { best : Solution
    , current : List Solution
    , seed : Seed
    }


type alias Solution =
    List ( Int, Int )


type Msg
    = Step Int


firstSize : Int
firstSize =
    4


secondSize : Int
secondSize =
    2


populationSize : Int
populationSize =
    100


mutationRate : Float
mutationRate =
    0.3


survivalRate : Float
survivalRate =
    0.3


crossoverRate : Float
crossoverRate =
    0.3


score : Solution -> Int
score solution =
    let
        missingPenalties : Int
        missingPenalties =
            firstSize * secondSize - Set.size (Set.fromList solution)

        equalPenalties : Int
        equalPenalties =
            foldlWithPrevious
                (\( f, s ) ( pf, ps ) acc ->
                    if pf == f then
                        if ps == s then
                            3 + acc

                        else
                            1 + acc

                    else if ps == s then
                        1 + acc

                    else
                        0 + acc
                )
                0
                solution

        firstDistance : Int
        firstDistance =
            List.range 1 firstSize
                |> List.map
                    (\first ->
                        solution
                            |> List.Extra.findIndices (\( f, _ ) -> f == first)
                            |> gaps
                            |> List.maximum
                            |> Maybe.withDefault 0
                    )
                |> List.maximum
                |> Maybe.withDefault 0

        secondDistance : Int
        secondDistance =
            List.range 1 secondSize
                |> List.map
                    (\second ->
                        solution
                            |> List.Extra.findIndices (\( _, s ) -> s == second)
                            |> gaps
                            |> List.maximum
                            |> Maybe.withDefault 0
                    )
                |> List.maximum
                |> Maybe.withDefault 0

        maxDistance : Int
        maxDistance =
            max firstDistance secondDistance
    in
    missingPenalties * -10000 + equalPenalties * -100 - maxDistance


gaps : List Int -> List Int
gaps list =
    foldlWithPrevious (\e p a -> (e - p) :: a) [] list


foldlWithPrevious : (a -> a -> b -> b) -> b -> List a -> b
foldlWithPrevious f v l =
    case l of
        [] ->
            v

        h :: t ->
            List.foldl (\e ( p, a ) -> ( e, f e p a )) ( h, v ) t
                |> Tuple.second


main : Program () Model Msg
main =
    Browser.sandbox
        { init = init
        , view = view
        , update = update
        }


init : Model
init =
    { best = []
    , current = []
    , seed = Random.initialSeed 0
    }
        |> update (Step 1)


view : Model -> Html Msg
view model =
    Html.div []
        [ Html.div [] [ viewSolution model.best ]
        , model.current
            |> List.map (\sol -> Html.li [] [ viewSolution sol ])
            |> Html.ul []
        , Html.button
            [ Html.Events.onClick (Step 1) ]
            [ Html.text "Step"
            ]
        , Html.text " "
        , Html.button
            [ Html.Events.onClick (Step 100) ]
            [ Html.text "Step 100"
            ]
        ]


viewSolution : Solution -> Html Msg
viewSolution solution =
    solution
        |> List.map viewTuple
        |> List.Extra.greedyGroupsOf firstSize
        |> List.map (\line -> Html.text (String.join " " line))
        |> (\l -> l ++ [ Html.text ("Score  " ++ String.fromInt (score solution)) ])
        |> List.intersperse (Html.br [] [])
        |> Html.p []


viewTuple : ( Int, Int ) -> String
viewTuple ( f, s ) =
    String.fromChar (Char.fromCode (Char.toCode 'A' + f - 1)) ++ String.fromInt s


update : Msg -> Model -> Model
update msg model =
    case msg of
        Step n ->
            repeat n step model


repeat : number -> (a -> a) -> a -> a
repeat n f x =
    if n <= 0 then
        x

    else
        repeat (n - 1) f (f x)


step : Model -> Model
step model =
    model
        |> fillToPopulation
        |> mutate
        |> crossover
        |> select model.current
        |> updateBest


mutate : Model -> Model
mutate model =
    model.current
        |> List.map mutateSolution
        |> Random.Extra.combine
        |> updatePopulationFromGenerator model


mutateSolution : Solution -> Random.Generator Solution
mutateSolution sol =
    withProbability mutationRate sol <|
        \_ -> sol |> List.map mutateTuple |> Random.Extra.combine


mutateTuple : ( Int, Int ) -> Random.Generator ( Int, Int )
mutateTuple p =
    withProbability mutationRate p <|
        \_ -> randomTuple


randomTuple : Random.Generator ( Int, Int )
randomTuple =
    Random.map2 Tuple.pair
        (Random.int 1 firstSize)
        (Random.int 1 secondSize)


withProbability : Float -> a -> (() -> Random.Generator a) -> Random.Generator a
withProbability p original f =
    Random.float 0 1
        |> Random.andThen
            (\r ->
                if r <= p then
                    f ()

                else
                    Random.constant original
            )


crossover : Model -> Model
crossover model =
    model.current
        |> List.map (crossoverSolution model.current)
        |> Random.Extra.combine
        |> updatePopulationFromGenerator model


updatePopulationFromGenerator : Model -> Random.Generator (List Solution) -> Model
updatePopulationFromGenerator model gen =
    let
        ( new, newSeed ) =
            Random.step gen model.seed
    in
    { model
        | current = new
        , seed = newSeed
    }


crossoverSolution : List Solution -> Solution -> Random.Generator Solution
crossoverSolution current sol =
    withProbability crossoverRate sol <|
        \() ->
            Random.Extra.sample current
                |> Random.andThen
                    (\maybePicked ->
                        case maybePicked of
                            Nothing ->
                                Random.constant sol

                            Just picked ->
                                List.map2 Random.Extra.choice picked sol
                                    |> Random.Extra.combine
                    )


select : List Solution -> Model -> Model
select old model =
    { model
        | current =
            model.current
                |> (++) old
                |> List.sortBy (\sol -> -(score sol))
                |> List.take (ceiling (survivalRate * toFloat populationSize))
    }


fillToPopulation : Model -> Model
fillToPopulation model =
    Random.list (populationSize - List.length model.current) randomSolution
        |> updatePopulationFromGenerator model


randomSolution : Random.Generator (List ( Int, Int ))
randomSolution =
    Random.list (firstSize * secondSize) randomTuple


updateBest : Model -> Model
updateBest model =
    { model
        | best =
            List.head model.current
                |> Maybe.withDefault model.best
    }
