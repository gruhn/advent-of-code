module Main where

import Data.Foldable (toList, maximumBy)
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import Data.Ord (comparing)

data State = State {
  turn :: Int,
  currentIndex :: Int,
  marbleSeq :: Seq Int,
  playerScores :: IntMap Int,
  playerCount :: Int
}

instance Show State where
  show state =
    let
      show_marble index value
        | index == state.currentIndex = "(" ++ show value ++ ")"
        | otherwise = show value
    in
      unwords $ toList $ Seq.mapWithIndex show_marble state.marbleSeq

initialState :: Int -> State
initialState player_count =
  State {
    turn = 0,
    currentIndex = 0,
    marbleSeq = Seq.singleton 0,
    playerScores = IntMap.empty,
    playerCount = player_count
  }

nextState :: State -> State
nextState state =
  -- assert (Seq.length state.marbleSeq > 0) $
  -- assert (state.playerCount > 0) $
  let new_turn = state.turn + 1 in
  if new_turn `mod` 23 == 0 then
    let
      removed_marble_index = (state.currentIndex - 7) `mod` Seq.length state.marbleSeq
      removed_marble = state.marbleSeq `Seq.index` removed_marble_index
      new_marble_seq = Seq.deleteAt removed_marble_index state.marbleSeq

      turn_score = new_turn + removed_marble
      player = (new_turn - 1) `mod` state.playerCount + 1
      new_player_scores = IntMap.insertWith (+) player turn_score state.playerScores
    in
      state {
        turn = new_turn,
        currentIndex = removed_marble_index,
        marbleSeq = new_marble_seq,
        playerScores = new_player_scores
      }
  else
    let
      new_index = ((state.currentIndex + 1) `mod` Seq.length state.marbleSeq) + 1
      new_marble_seq = Seq.insertAt new_index new_turn state.marbleSeq
    in
      state {
        turn = new_turn,
        currentIndex = new_index,
        marbleSeq = new_marble_seq
      }

winningScore :: Int -> Int -> Int
winningScore player_count final_marble =
  let
    final_state = iterate nextState (initialState player_count) !! final_marble
    (_player, high_score) = maximumBy (comparing snd) $ IntMap.toList final_state.playerScores
  in
    high_score

main :: IO ()
main = do
  putStrLn "Tests: "
  print $ winningScore 10 1618 == 8317
  print $ winningScore 13 7999 == 146373
  print $ winningScore 17 1104 == 2764
  print $ winningScore 21 6111 == 54718
  print $ winningScore 30 5807 == 37305

  -- 439 players; last marble is worth 71307 points
  let player_count = 439
  let final_marble = 71307

  putStr "Part 1: "
  print $ winningScore player_count final_marble

  putStr "Part 2: "
  print $ winningScore player_count (final_marble*100)

