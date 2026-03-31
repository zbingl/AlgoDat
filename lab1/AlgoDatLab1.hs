module Main where

import qualified Data.Map.Strict as Map
import qualified Data.Set        as Set
import qualified Data.Sequence   as Seq
import           Data.Sequence   (Seq(..), (|>))
import           Data.Maybe      (fromMaybe)

-- Graph is an adjacency map: node -> set of neighbours
type Graph = Map.Map String (Set.Set String)

main :: IO ()
main = do
  input <- getContents
  let ls        = lines input
      nSingle   = read (words (head ls) !! 0) :: Int
      nDouble   = read (words (head ls) !! 1) :: Int
      nodes     = take nSingle (tail ls)
      queries   = take nDouble (drop (1 + nSingle) ls)
      graph     = buildGraph nodes
  mapM_ (putStrLn . runQuery graph) queries

runQuery :: Graph -> String -> String
runQuery graph line =
  case words line of
    (a:b:_) -> bfs a b graph
    _       -> "invalid query"

-- Build adjacency map: O(n^2 * w) where w = word length, unavoidable for edge discovery
buildGraph :: [String] -> Graph
buildGraph nodes =
  Map.fromListWith Set.union
    [ (x, Set.singleton y)
    | x <- nodes
    , y <- nodes
    , x /= y
    , hasEdge x y ]

hasEdge :: String -> String -> Bool
hasEdge w1 w2 =
  let suffix = drop 1 w1
  in  all (\c -> charCount c suffix <= charCount c w2) suffix

charCount :: Char -> String -> Int
charCount c = length . filter (== c)

-- BFS: O(n + m) using a proper FIFO queue (Data.Sequence)
bfs :: String -> String -> Graph -> String
bfs start end graph
  | start == end = "0"
  | otherwise    = go (Seq.singleton (start, 0)) (Set.singleton start)
  where
    go Empty _ = "Impossible"
    go ((node, depth) :<| rest) visited
      | end `Set.member` newNeighbours = show (depth + 1)
      | otherwise                      = go newQueue newVisited
      where
        allNeighbours = fromMaybe Set.empty (Map.lookup node graph)
        newNeighbours = Set.difference allNeighbours visited
        newVisited    = Set.union visited newNeighbours
        newQueue      = foldl (|>) rest [(n, depth + 1) | n <- Set.toList newNeighbours]

