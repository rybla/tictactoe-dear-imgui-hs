{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}

module Main (main) where

import Control.Exception (bracket, bracket_)
import Control.Monad (unless, forM_, when)
import Control.Monad.Managed
import Data.IORef
import Data.List (maximumBy, minimumBy)
import Data.Maybe (isJust, isNothing)
import Data.Ord (comparing)
import qualified Data.Text as T
import Graphics.GL
import SDL
import System.Random (randomRIO)

import DearImGui
import DearImGui.SDL
import DearImGui.SDL.OpenGL
import DearImGui.OpenGL3

--------------------------------------------------------------------------------
-- Game Types & State
--------------------------------------------------------------------------------

data Player = PlayerX | PlayerO
  deriving (Eq, Show)

data GameMode = PvP | PvEasyAI | PvHardAI
  deriving (Eq, Show)

data GameStatus = Ongoing | Won Player | Draw
  deriving (Eq, Show)

data GameState = GameState
  { board       :: [Maybe Player] -- Length 9
  , currentTurn :: Player
  , status      :: GameStatus
  , mode        :: GameMode
  , scoreX      :: Int
  , scoreO      :: Int
  , scoreDraw   :: Int
  } deriving (Show)

initialState :: GameState
initialState = GameState
  { board       = replicate 9 Nothing
  , currentTurn = PlayerX
  , status      = Ongoing
  , mode        = PvP
  , scoreX      = 0
  , scoreO      = 0
  , scoreDraw   = 0
  }

resetBoard :: GameState -> GameState
resetBoard s = s
  { board       = replicate 9 Nothing
  , currentTurn = PlayerX
  , status      = Ongoing
  }

--------------------------------------------------------------------------------
-- Game Logic
--------------------------------------------------------------------------------

winLines :: [[Int]]
winLines =
  [ [0, 1, 2], [3, 4, 5], [6, 7, 8] -- rows
  , [0, 3, 6], [1, 4, 7], [2, 5, 8] -- cols
  , [0, 4, 8], [2, 4, 6]            -- diagonals
  ]

checkGameStatus :: [Maybe Player] -> GameStatus
checkGameStatus b
  | any (isWon PlayerX) winLines = Won PlayerX
  | any (isWon PlayerO) winLines = Won PlayerO
  | all isJust b = Draw
  | otherwise = Ongoing
  where
    isWon p line = all (\idx -> b !! idx == Just p) line

replaceAt :: Int -> a -> [a] -> [a]
replaceAt idx val xs = take idx xs ++ [val] ++ drop (idx + 1) xs

makeMove :: Int -> GameState -> GameState
makeMove idx state
  | idx < 0 || idx >= 9 = state
  | isJust (board state !! idx) = state
  | status state /= Ongoing = state
  | otherwise =
      let newBoard = replaceAt idx (Just (currentTurn state)) (board state)
          newStatus = checkGameStatus newBoard
          nextPlayer = if currentTurn state == PlayerX then PlayerO else PlayerX
          updatedState = state { board = newBoard, status = newStatus, currentTurn = nextPlayer }
      in case newStatus of
           Won PlayerX -> updatedState { scoreX = scoreX state + 1 }
           Won PlayerO -> updatedState { scoreO = scoreO state + 1 }
           Draw        -> updatedState { scoreDraw = scoreDraw state + 1 }
           Ongoing     -> updatedState

--------------------------------------------------------------------------------
-- AI Opponents (Minimax and Easy)
--------------------------------------------------------------------------------

getEmptyIndices :: [Maybe Player] -> [Int]
getEmptyIndices b = [ idx | (idx, cell) <- zip [0..] b, isNothing cell ]

-- Minimax logic: AI is PlayerO (maximizing), PlayerX is minimizing
minimax :: [Maybe Player] -> Bool -> (Int, Int)
minimax b isMaxing
  | checkGameStatus b == Won PlayerO = (10, -1)
  | checkGameStatus b == Won PlayerX = (-10, -1)
  | checkGameStatus b == Draw        = (0, -1)
  | isMaxing =
      let emptyIndices = getEmptyIndices b
          evals = map (\idx ->
            let nb = replaceAt idx (Just PlayerO) b
                (score, _) = minimax nb False
            in (score, idx)) emptyIndices
      in maximumBy (comparing fst) evals
  | otherwise =
      let emptyIndices = getEmptyIndices b
          evals = map (\idx ->
            let nb = replaceAt idx (Just PlayerX) b
                (score, _) = minimax nb True
            in (score, idx)) emptyIndices
      in minimumBy (comparing fst) evals

getBestMove :: [Maybe Player] -> IO Int
getBestMove b = do
  let (_, bestMove) = minimax b True
  return bestMove

getEasyMove :: [Maybe Player] -> IO Int
getEasyMove b = do
  let emptyIndices = getEmptyIndices b
  if null emptyIndices
    then return (-1)
    else do
      rIdx <- randomRIO (0, length emptyIndices - 1)
      return (emptyIndices !! rIdx)

--------------------------------------------------------------------------------
-- Colors (Neon Dark Theme Palette)
--------------------------------------------------------------------------------

colorCyan :: ImVec4
colorCyan = ImVec4 0.0 1.0 1.0 1.0

colorMagenta :: ImVec4
colorMagenta = ImVec4 1.0 0.0 1.0 1.0

colorYellow :: ImVec4
colorYellow = ImVec4 1.0 1.0 0.0 1.0



--------------------------------------------------------------------------------
-- Main Entry Point
--------------------------------------------------------------------------------

main :: IO ()
main = do
  initializeAll
  runManaged do
    -- Create SDL Window with OpenGL 3 Context
    let title = "Tic-Tac-Toe GUI"
        config = defaultWindow
          { windowGraphicsContext = OpenGLContext defaultOpenGL { glProfile = Core Normal 3 3 }
          , windowInitialSize = V2 480 620
          }
    window <- managed $ bracket (createWindow title config) destroyWindow
    glContext <- managed $ bracket (glCreateContext window) glDeleteContext
    
    -- Initialize ImGui Context
    _ <- managed $ bracket createContext destroyContext
    
    -- Initialize Platform/Renderer Backends
    _ <- managed_ $ bracket_ (sdl2InitForOpenGL window glContext) sdl2Shutdown
    _ <- managed_ $ bracket_ openGL3Init openGL3Shutdown
    
    -- Setup Game State Ref
    gameStateRef <- liftIO $ newIORef initialState
    
    -- Run Main Event & Rendering Loop
    liftIO $ mainLoop window gameStateRef

--------------------------------------------------------------------------------
-- Main Loop & UI Layout
--------------------------------------------------------------------------------

mainLoop :: Window -> IORef GameState -> IO ()
mainLoop window stateRef = do
  shouldQuit <- checkEvents
  unless shouldQuit do
    -- Process AI Turn if applicable
    st <- readIORef stateRef
    when (status st == Ongoing && currentTurn st == PlayerO && mode st /= PvP) do
      aiMoveIdx <- case mode st of
        PvEasyAI -> getEasyMove (board st)
        PvHardAI -> getBestMove (board st)
        PvP      -> return (-1)
      when (aiMoveIdx /= -1) do
        modifyIORef' stateRef (makeMove aiMoveIdx)
    
    -- Build new ImGui frame
    openGL3NewFrame
    sdl2NewFrame
    newFrame
    
    -- Render UI widgets
    drawUI stateRef
    
    -- Clear and Render
    glClear GL_COLOR_BUFFER_BIT
    render
    openGL3RenderDrawData =<< getDrawData
    glSwapWindow window
    
    mainLoop window stateRef

checkEvents :: IO Bool
checkEvents = do
  pollEventWithImGui >>= \case
    Nothing -> return False
    Just event -> do
      if isQuit event
        then return True
        else checkEvents
  where
    isQuit event = SDL.eventPayload event == SDL.QuitEvent

drawUI :: IORef GameState -> IO ()
drawUI stateRef = do
  st <- readIORef stateRef
  
  -- Center and pin the game window relative to the SDL window canvas
  posRef <- newIORef (ImVec2 10 10)
  setNextWindowPos posRef ImGuiCond_Always Nothing
  sizeRef <- newIORef (ImVec2 460 570)
  setNextWindowSize sizeRef ImGuiCond_Always
  
  visible <- begin "Tic-Tac-Toe"
  when visible do
    -- 1. TITLE
    goldRef <- newIORef (ImVec4 1.0 0.8 0.0 1.0)
    textColored goldRef "=== TIC-TAC-TOE HASKELL ==="
    spacing
    separator
    spacing
    
    -- 2. GAME MODE SETTINGS
    text "Game Mode:"
    
    pvpClicked <- radioButton "Local 2 Player" (mode st == PvP)
    when pvpClicked do
      modifyIORef' stateRef (\s -> resetBoard s { mode = PvP })
      
    sameLine
    easyClicked <- radioButton "AI (Easy)" (mode st == PvEasyAI)
    when easyClicked do
      modifyIORef' stateRef (\s -> resetBoard s { mode = PvEasyAI })
      
    sameLine
    hardClicked <- radioButton "AI (Impossible)" (mode st == PvHardAI)
    when hardClicked do
      modifyIORef' stateRef (\s -> resetBoard s { mode = PvHardAI })
      
    spacing
    separator
    spacing
    
    -- 3. STATUS BAR (Turn indicator or Winner banner)
    case status st of
      Ongoing -> do
        let turnText = "Current Turn: Player " <> (if currentTurn st == PlayerX then "X (Cyan)" else "O (Magenta)")
            turnColor = if currentTurn st == PlayerX then colorCyan else colorMagenta
        tcRef <- newIORef turnColor
        textColored tcRef turnText
      Won PlayerX -> do
        tcRef <- newIORef colorCyan
        textColored tcRef "RESULT: Player X Wins! 🎉🏆"
      Won PlayerO -> do
        tcRef <- newIORef colorMagenta
        textColored tcRef "RESULT: Player O Wins! 🎉🏆"
      Draw -> do
        tcRef <- newIORef colorYellow
        textColored tcRef "RESULT: It's a Draw! 🤝"
        
    spacing
    separator
    spacing
    
    -- 4. 3x3 TIC-TAC-TOE BOARD
    -- Push layout formatting (spacing and rounding) for the board buttons
    buttonPadding <- newIORef (ImVec2 34 34)
    pushStyleVar ImGuiStyleVar_FramePadding buttonPadding
    
    buttonSpacing <- newIORef (ImVec2 8 8)
    pushStyleVar ImGuiStyleVar_ItemSpacing buttonSpacing
    
    forM_ [0..2] \row -> do
      forM_ [0..2] \col -> do
        let idx = row * 3 + col
            cell = board st !! idx
            cellText = case cell of
              Nothing      -> "   "
              Just PlayerX -> " X "
              Just PlayerO -> " O "
            label = cellText <> "##cell_" <> T.pack (show idx)
              
        -- Dynamic theme styling for buttons depending on current contents
        case cell of
          Just PlayerX -> do
            btnRef <- newIORef (ImVec4 0.0 0.25 0.25 1.0)
            btnHRef <- newIORef (ImVec4 0.0 0.35 0.35 1.0)
            btnARef <- newIORef (ImVec4 0.0 0.45 0.45 1.0)
            pushStyleColor ImGuiCol_Button btnRef
            pushStyleColor ImGuiCol_ButtonHovered btnHRef
            pushStyleColor ImGuiCol_ButtonActive btnARef
            
            tRef <- newIORef colorCyan
            pushStyleColor ImGuiCol_Text tRef
          Just PlayerO -> do
            btnRef <- newIORef (ImVec4 0.25 0.0 0.25 1.0)
            btnHRef <- newIORef (ImVec4 0.35 0.0 0.35 1.0)
            btnARef <- newIORef (ImVec4 0.45 0.0 0.45 1.0)
            pushStyleColor ImGuiCol_Button btnRef
            pushStyleColor ImGuiCol_ButtonHovered btnHRef
            pushStyleColor ImGuiCol_ButtonActive btnARef
            
            tRef <- newIORef colorMagenta
            pushStyleColor ImGuiCol_Text tRef
          Nothing -> do
            btnRef <- newIORef (ImVec4 0.12 0.12 0.14 1.0)
            btnHRef <- newIORef (ImVec4 0.18 0.18 0.22 1.0)
            btnARef <- newIORef (ImVec4 0.08 0.08 0.10 1.0)
            pushStyleColor ImGuiCol_Button btnRef
            pushStyleColor ImGuiCol_ButtonHovered btnHRef
            pushStyleColor ImGuiCol_ButtonActive btnARef
            
            tRef <- newIORef (ImVec4 1.0 1.0 1.0 0.3)
            pushStyleColor ImGuiCol_Text tRef
            
        -- Draw grid button
        clicked <- button label
        popStyleColor 4
        
        when clicked do
          -- Only allow move if ongoing, cell is empty, and it is the human's turn (or local PvP)
          when (status st == Ongoing && isNothing cell && (mode st == PvP || currentTurn st == PlayerX)) do
            modifyIORef' stateRef (makeMove idx)
            
        if col < 2
          then sameLine
          else return ()
          
    popStyleVar 2 -- Restore frame padding & spacing
    
    spacing
    separator
    spacing
    
    -- 5. SCOREBOARD PANEL
    text "Scoreboard:"
    
    cyanTextRef <- newIORef colorCyan
    magentaTextRef <- newIORef colorMagenta
    yellowTextRef <- newIORef colorYellow
    
    textColored cyanTextRef $ "  Player X: " <> T.pack (show (scoreX st))
    sameLine
    textColored magentaTextRef $ "  Player O: " <> T.pack (show (scoreO st))
    sameLine
    textColored yellowTextRef $ "  Draws: " <> T.pack (show (scoreDraw st))
    
    spacing
    separator
    spacing
    
    -- 6. CONTROL BUTTONS
    btnResetClicked <- button "Restart Game"
    when btnResetClicked do
      modifyIORef' stateRef resetBoard
      
    sameLine
    btnResetScoresClicked <- button "Reset Scores"
    when btnResetScoresClicked do
      modifyIORef' stateRef (\s -> (resetBoard s) { scoreX = 0, scoreO = 0, scoreDraw = 0 })
      
  end
