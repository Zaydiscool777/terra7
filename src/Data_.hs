{-# LANGUAGE BlockArguments #-}
module Data_ where

import Types

import Linear

tiles :: [ [[Char]] ]
tiles =
  map lines
    [
      "       1      \n\
      \1 11111111111 \n\
      \1 3           \n\
      \111111   11111\n\
      \          2   \n\
      \   111111111  ",
      "       1      \n\
      \1 11111111111 \n\
      \1         2   \n\
      \111111   11111\n\
      \          3   \n\
      \   111111111  ",
      "       1  2   \n\
      \1 11111111111 \n\
      \1         3   \n\
      \111111   11111\n\
      \              \n\
      \   111111111  ",
      "          3   \n\
      \1 11 11   111 \n\
      \    2  1      \n\
      \11  11  11   1\n\
      \              \n\
      \   11  1 11   ",
      "              \n\
      \              \n\
      \    3         \n\
      \11  11  11   1\n\
      \  1  1  1  21 \n\
      \   11  1 11   ",
      "       1      \n\
      \1 11111111211 \n\
      \1             \n\
      \1        11111\n\
      \14        3   \n\
      \11111111111111"
    ]

-- tiles :: Int -> Maybe [(Char, Rectangle)]

playerRad, tilesLen, enemRad :: Num a => a
playerRad = 15
tilesLen = 100
enemRad = playerRad

keysint :: [Int]
keysint = concat [[0, 4, 5, 24, 25, 32, 39, 59, 61, 96],
  [44..57], [65..93], [256..269], [280..284], [290..301], [320..336], [340..348]]

restart :: LevelData
restart = LevelData {
  _player = Player {
    _ppos = undefined,
    _uvel = V2 0 0,
    _tvel = V2 0 0,
    _air = True
  },
  _lvlnum = 0,
  _enemies = undefined
}
