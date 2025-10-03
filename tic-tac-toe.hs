data Player = PlayerX | PlayerO deriving (Eq, Show)

data Cell = Empty | Taken Player deriving (Eq, Show)

type Board = [Cell]

emptyBoard :: Board
emptyBoard = replicate 9 Empty

score :: Board -> Int
score board =
  case winner board of
    Just PlayerX -> 1
    Just PlayerO -> -1
    Nothing -> 0

-- wissel van speler
switchPlayer :: Player -> Player
switchPlayer PlayerX = PlayerO
switchPlayer PlayerO = PlayerX

possibleMoves :: Board -> Player -> [Board]
possibleMoves board currentPlayer =
  [ take index board ++ [Taken currentPlayer] ++ drop (index + 1) board
    | (index, cell) <- zip [0 ..] board,
      cell == Empty
  ]

-- Winnende lijnen
winningLines :: [[Int]]
winningLines =
  [ [0, 1, 2],
    [3, 4, 5],
    [6, 7, 8], -- rij
    [0, 3, 6],
    [1, 4, 7],
    [2, 5, 8], -- kolom
    [0, 4, 8],
    [2, 4, 6] -- diagonaal
  ]

winner :: Board -> Maybe Player
winner board = findWinner winningLines
  where
    -- bekijk de lijst van lijnen
    findWinner [] = Nothing -- geen lijnen meer over, geen winnaar (base case om errors te voorkomen)
    findWinner (line : rest) =
      -- pak de eerste lijn van de winningLines array
      case checkLine line of
        Just p -> Just p -- winnaar gevonden op deze lijn, methode is klaar
        Nothing -> findWinner rest -- probeer de volgende lijn, recursieve aanroep met "rest"

    -- controleer of alle cellen op deze lijn dezelfde speler hebben
    checkLine [a, b, c] =
      case (board !! a, board !! b, board !! c) of
        (Taken p, Taken q, Taken r)
          | p == q && q == r -> Just p -- alle 3 hetzelfde
        _ -> Nothing -- anders geen winnaar

minimax :: Board -> Player -> Int
minimax board player =
  case winner board of -- check of t bord al een winnaar heeft
    Just _ -> score board -- bord heeft een winnaar
    Nothing ->
      -- bord heeft nog geen winnaar
      let moves = possibleMoves board player -- bereken alle mogelijke zetten
       in if null moves
            then 0 -- geen zetten meer, dus gelijkspel
            else
              let scores = map (\b -> minimax b (switchPlayer player)) moves
               in if player == PlayerX
                    then maximum scores -- X wil hoge score
                    else minimum scores -- O wil lage score
