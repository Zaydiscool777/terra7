{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LexicalNegation #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE NamedFieldPuns #-}

module Lib where

import Data_
import Types
import Utils (rectTo2V, _LevelData, appMaybe)

import Raylib.Core.Textures as Texture (drawTextureV)
import Raylib.Core.Text (drawText, measureText)
import Raylib.Core.Shapes (checkCollisionRecs)

import Raylib.Types.Core (Rectangle (..), Vector2)
import Raylib.Types.Core.Camera (Camera2D (Camera2D))
import Raylib.Types.Core.Textures as Textures (Texture)

import Raylib.Util.Colors (white, black, red)
import Raylib.Util.GUI (guiButton)

import Control.Lens
  (Field1 (_1), Field2 (_2), Field3 (_3),
  (%~), (&), (.~), (^.),
  itoList,
  both, traversed)
import Control.Monad (forM, forM_, guard, msum)
import qualified Data.Map as M
import Data.Maybe (listToMaybe, fromMaybe)
import Linear (R1 (_x), R2 (_y), V2 (V2))
import Data.List ((!?))

-- draw

-- thanks to https://discord.com/users/1276891525451743295
drawtiles :: Int -> M.Map Char Texture -> IO ()
drawtiles l i = forM_ (ixtiles l) \((x, y), i') -> case M.lookup i' i of
  Just tex -> drawTextureV tex (fromIntegral . (* tilesLen) <$> V2 x y) white
  Nothing -> return () -- error $ "failed texture lookup: " ++ show (i', x, y)

drawplayer :: Vector2 -> Texture -> IO ()
drawplayer v i = drawTextureV i (v - pure playerRad) white

drawenems :: [Vector2] -> Texture -> IO ()
drawenems v' i = forM_ v' \v -> drawTextureV i (v - pure enemRad) red

drawgui :: (Float, Float) -> IO (Maybe Int)
drawgui (w, h) = do
  let m = length tiles
  let ah = h / fromIntegral m
  clicks <- forM [0..m - 1] \x -> do
    clicked <- guiButton Rectangle {
      rectangle'x = 0,
      rectangle'y = fromIntegral x * ah,
      rectangle'width = w,
      rectangle'height = ah
    } (Just (show (succ x)))
    return if clicked then Just x else Nothing
  return (msum clicks)

drawmain :: (Int, Int) -> IO Bool
drawmain (w, h) = do
  tw <- measureText "game" 240
  drawText "game" ((w `div` 2) - (tw `div` 2)) (h `div` 6) 240 black
  guiButton Rectangle {
    rectangle'x = 0,
    rectangle'y = fromIntegral (h `div` 2),
    rectangle'width = fromIntegral w,
    rectangle'height = fromIntegral (h `div` 2)
  } (Just "start")

-- misc

move :: Int -> Player -> Player
move l Player {_ppos, _uvel, _tvel, _air} =
  Player {_ppos = p' + t', _uvel = V2 0 0, _tvel = t', _air = a'}
  where
    l' = [intToRect ac | (ac, d) <- ixtiles l, d == '1']
    t1 = (_uvel + V2 0 1 +) $ _tvel & _x %~ (* 0.7)
    (p', t', a') = foldr block (_ppos, t1, _air) l'

block :: Rectangle -> (Vector2, Vector2, Bool) -> (Vector2, Vector2, Bool)
block (Rectangle rx ry rw rh) t@(V2 px py, V2 tx ty, _) = (blockv . blockh) t
  where
    pr = playerRad
    -- thanks to https://discord.com/users/1276891525451743295
    blockv = if
      | not (px + pr > rx && px - pr < rx + rw) -> id
      | py + pr <= ry && py + ty + pr >= ry ->
        (_1._y .~ ry - pr) . (_2._y .~ 0) . (_3 .~ False)
      | py - pr >= ry + rh && py + ty - pr <= ry + rh ->
        (_1._y .~ ry + rh + pr) . (_2._y .~ 0)
      | otherwise -> id
    blockh = if
      | not (py + pr > ry && py - pr < ry + rh) -> id
      | px + pr <= rx && px + tx + pr >= rx ->
        (_1._x .~ rx - pr) . (_2._x .~ 0)
      | px - pr >= rx + rw && px + tx - pr <= rx + rw ->
        (_1._x .~ rx + rw + pr) . (_2._x .~ 0)
      | otherwise -> id

updenem :: Int -> Enemy -> Enemy -- very similar to move. can I join them?
updenem l Enemy {_epos, _evel} = Enemy {_epos = p', _evel = v'}
  where
    l' = [intToRect ca | (ca, d) <- ixtiles l, d == '1']
    t1 = (_evel + V2 0 1 +) $ _evel & _x %~ (* 0.7)
    (p', v', _) = foldr block (_epos, t1, False) l'

inputted :: Model -> Model
inputted m@(Level (LevelData {..}) p) =
  case chlvl (_player^.ppos) _lvlnum of
    Continue -> m & _LevelData %~
      (player %~ move _lvlnum)
      . (enemies.traversed %~ updenem _lvlnum)
      . chkenems
    LevelsEnd -> Main p
    Next -> Level (tolevel (succ _lvlnum)) p
inputted m = m

chlvl :: Vector2 -> Int -> Chlvl
chlvl p l = if
  | not $ any ((== '2') . snd) at_blocks -> Continue
  | succ l >= length tiles -> LevelsEnd
  | otherwise -> Next
  where
    at_blocks = [b | b@(x, _) <- ixtiles l, (fst . rectTo2V . intToRect) x == rounded p]

tolevel :: Int -> LevelData
tolevel l = restart
  & lvlnum .~ l
  & player.ppos %~ startPos l
  & enemies .~ startEnems l

chkenems :: LevelData -> LevelData
chkenems l = if any (chkenem (l^.player)) (l^.enemies) then tolevel (l^.lvlnum) else l

chkenem :: Player -> Enemy -> Bool
chkenem p' e' = checkCollisionRecs p e
  where
    p = let V2 px py = p'^.ppos in Rectangle px py pr pr
    e = let V2 ex ey = e'^.epos in Rectangle ex ey er er
    (pr, er) = (playerRad, enemRad)

startPos :: Int -> Vector2 -> Vector2
startPos l = appMaybe ((+ pure (tilesLen / 2)) . fst . rectTo2V . intToRect
  <$> listToMaybe [v | (v, t) <- ixtiles l, t == '3'])

startEnems :: Int -> [Enemy]
startEnems l = do
  (ca, d) <- ixtiles l
  guard (d == '4')
  let x = ((+ pure (tilesLen / 2)) . fst . rectTo2V . intToRect) ca
  return Enemy {_epos = x, _evel = V2 5 0}

centerCam :: Vector2 -> Int -> Int -> Camera2D
centerCam v c d = Camera2D ((/ 2) . fromIntegral <$> V2 c d) v 0 1

intToRect :: (Int, Int) -> Rectangle
intToRect z =
  let (x', y') = (both %~ fromIntegral . (* tilesLen)) z
  in Rectangle x' y' tilesLen tilesLen

rounded :: Vector2 -> Vector2
rounded p = (fromIntegral :: Int -> Float) . (* tilesLen) . (`div` tilesLen) . floor <$> p

ixtiles :: Int -> [((Int, Int), Char)]
ixtiles l = [((c, a), d) |
  let row = fromMaybe [] (tiles !? l),
  (a, b) <- itoList row, -- a is column number
  (c, d) <- itoList b]
