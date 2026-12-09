module HexSolver where
import Hex
import Data.List

type Rating = Int 

-- whoWillWin takes a game and returns the player who should win the game, assuming both players play to win
whoWillWin :: Game -> Player
whoWillWin game@(_, player, _) = 
    case getWinner game of 
        Just Hori -> Hori
        Just Vert -> Vert
        Nothing -> 
            let moves = legalMoves game
                nextGames = map (makeMove game) moves 
                results = [whoWillWin g | Just g <- nextGames]
            in case player of
                Hori ->
                    if Hori `elem` results then Hori else Vert
                Vert ->
                    if Vert `elem` results then Vert else Hori
                    

-- bestMove takes a game and returns a move that can win the game
-- always returns a move if legal moves exist (even if losing)
-- returns Nothing if no legal moves exist
bestMove :: Game -> Maybe Move
bestMove game@(_, player, _) = 
    let moves = legalMoves game
        winningMoves =
            [move | move <- moves, 
                    Just nextGame <- [makeMove game move], 
                    whoWillWin nextGame == player]
    in case winningMoves of
        (moveW:_) -> Just moveW
        []       -> case moves of
                        (moveL:_) -> Just moveL
                        []       -> Nothing



-- whoMightWin is a modified version of whoWillWin, which takes a game and a depth, and returns a rating
-- Hori tries to manimize rating, Vert tries to minimize the rating
-- same logic as whoWillWin, but with "depth" which lowers by 1 at each step, and cuts off early once depth reaches 0 
whoMightWin :: Game -> Int -> Rating
whoMightWin game@(_, player, _) depth =
    if depth <= 0 || getWinner game /= Nothing then
        rateGame game
    else
        let moves = legalMoves game
            nextGames = map (makeMove game) moves
            results = [whoMightWin g (depth - 1) | Just g <- nextGames]
        in case results of
            [] -> rateGame game
            _  -> bestRating player results


bestRating :: Player -> [Rating] -> Rating
bestRating Hori results =
    case find (== hWinRate) results of
        Just rating -> rating
        Nothing     -> maximum results

bestRating Vert results =
    case find (== vWinRate) results of
        Just rating -> rating
        Nothing     -> minimum results


goodMove :: Game -> Int -> Maybe Move
goodMove game@(_, player, _) depth =
    if depth <= 0 || getWinner game /= Nothing then
        Nothing
    else
        let moves = legalMoves game
            results =
                [(move, whoMightWin nextGame (depth - 1))
                | move <- moves,
                  Just nextGame <- [makeMove game move]]
        in case results of
            [] -> Nothing
            _  ->
                case find (isWinningResult player) results of
                    Just (move, _) -> Just move
                    Nothing ->
                        case player of
                            Hori -> Just (fst (maximumBy compareRatings results))
                            Vert -> Just (fst (minimumBy compareRatings results))
                            where compareRatings (_, r1) (_, r2) = compare r1 r2

isWinningResult :: Player -> (Move, Rating) -> Bool
isWinningResult Hori (_, rating) = rating == hWinRate
isWinningResult Vert (_, rating) = rating == vWinRate





hWinRate :: Rating
hWinRate = 999
vWinRate :: Rating
vWinRate = -999

-- rateGame takes a game and returns a rating, 
-- returns a fixed number if game is already won, calls eveluateBoard if ongoing
-- score is determined by how close a cluster is to each winning side for the player
-- rating is based on the highest scoring cluster for each side
-- note: only one cluster for each player is checked
rateGame :: Game -> Rating
rateGame game = 
    case getWinner game of 
        Just Hori -> hWinRate
        Just Vert -> vWinRate
        Nothing   -> evaluateBoard game

-- evaluateBoard takes a game and returns a Rating,
-- calculates score using playerScore
-- extra check to make sure score is less than a won game, although it shouldnt ever get that high
-- also gives +1 rating to the current player
evaluateBoard :: Game -> Rating
evaluateBoard game@(_,p,_) =
    let horiScore = playerScore Hori game
        vertScore = playerScore Vert game
        score = horiScore - vertScore

    in case p of
        Hori -> max (-998) (min 998 (score + 1))
        Vert -> max (-998) (min 998 (score - 1))

-- playerScore takes a player and game, returns a score
-- gets list of all clusters, filters to current player, and returns the highest scoring one + the sum of them all 
-- returns 0 if player has no clusters
playerScore :: Player -> Game -> Int
playerScore player (board, _, size) =
    let clusters = getClusters (board, player, size)

        playerClusters =
            filter (\cluster -> case cluster of
                ((_, p):_) -> p == player
                []         -> False) clusters

        scores = map (clusterScore player size) playerClusters

    in (maximum (0 : scores)) + (sum scores)

-- getClusters takes a Game and returns all clusters on the board
-- it selects a cell, calls getCluster on it, and removes those cells from remaining list
getClusters :: Game -> [[Cell]]
getClusters (board, player, size) = aux board
    where
        aux [] = []
        aux (c:remaining) =
            let cluster = getCluster (board, player, size) c
                newRemaining = [x | x <- remaining, not (elem x cluster)]
            in cluster : aux newRemaining

-- getCluster takes a game and cell and returns a list all cells of the same connected cluster
-- cluster: group of cells that belong to the same player, and are connected
getCluster :: Game -> Cell -> [Cell]
getCluster g c = aux g [c] [c]
    where aux _ acc [] = acc
          aux game@(board,_,_) acc (curr:check) = 
            let tmp = [ x | x<-(adjSimilar board curr), not (elem x acc) ]
                newChecks = tmp ++ check
                newAcc = tmp ++ acc
            in aux game newAcc newChecks

-- clusterDistances takes a player, the board size (int), and a cluster ([cell]) and returns the distances to the end for that player
-- left-right for Hori and up-down for Vert
clusterDistances :: Player -> Integer -> [Cell] -> (Integer, Integer)
clusterDistances player size cluster =
    let coordinates = case player of
            Hori -> map (fst . fst) cluster
            Vert -> map (snd . fst) cluster

        closestEdge = minimum coordinates
        furthestEdge = size - 1 - maximum coordinates

    in (closestEdge, furthestEdge)

-- clusterScore takes a player, the board size, and a cluster and returns a score for the cluster (int)
-- rewards being closer to both ends
clusterScore :: Player -> Integer -> [Cell] -> Int
clusterScore player size cluster =
    let (d1, d2) = clusterDistances player size cluster
    in fromInteger ((size - (d1 + d2)))
