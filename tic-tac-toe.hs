data Player = PlayerX | PlayerO deriving (Eq, Show)

data Cell = Empty | Taken Player deriving (Eq, Show)

type Board = [Cell]

-- of een leeg bord, of zelf een bord invullen met de posities
startBoard :: Board
-- startBoard = [ Taken PlayerX, Taken PlayerO, Empty,
--                Empty, Empty, Empty,
--                Empty, Empty, Taken PlayerO ]
startBoard = replicate 9 Empty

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
minimax currentBoard currentPlayer =
  case winner currentBoard of
    Just _ -> score currentBoard -- het bord heeft een winnaar, return de score
    Nothing -> -- bord heeft nog geen winnaar, ga door
      let possibleNextBoards = possibleMoves currentBoard currentPlayer -- alle mogelijke zetten
      in if null possibleNextBoards
           then 0 -- geen zetten meer mogelijk en geen winnaar == gelijkspel
           else
             let nextBoardScores = map (\b -> minimax b (switchPlayer currentPlayer)) possibleNextBoards
             in if currentPlayer == PlayerX
                   then maximum nextBoardScores -- X wil de hoogste score
                   else minimum nextBoardScores -- O wil de laagste score

bestMove :: Board -> Player -> Board
bestMove board player =
  -- bereken alle mogelijke zetten met het huidige bord en speler
  let moves = possibleMoves board player 
  -- bereken de score van het bord nadat de andere speler een zet heeft gemaakt
      scoredBoards = [(b, minimax b (switchPlayer player)) | b <- moves]
  -- als playerX, kies de hoogste score, als playerO, kies de laagste score    
   in if player == PlayerX
        then fst $ boardWithHighestScore scoredBoards
        else fst $ boardWithLowestScore scoredBoards
  where
    -- loop door de scoredBoards lijst, en vergelijk van alle borden de score
    -- geef het bord met de hoogste score terug
    boardWithHighestScore :: [(Board, Int)] -> (Board, Int)
    boardWithHighestScore = foldl1 (\b1@(_, s1) b2@(_, s2) -> if s2 > s1 then b2 else b1)
    -- hetzelfde maar dan voor de laagste score
    boardWithLowestScore :: [(Board, Int)] -> (Board, Int)
    boardWithLowestScore = foldl1 (\b1@(_, s1) b2@(_, s2) -> if s2 < s1 then b2 else b1)

