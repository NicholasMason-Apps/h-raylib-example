{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskell #-}

module Main where

import Raylib.Core 
import Raylib.Core.Camera 
import Raylib.Core.Models 
import Raylib.Core.Text 
import Raylib.Types.Core 
import Raylib.Types 
import Raylib.Util 
import Raylib.Util.Colors 

startup :: IO Camera3D
startup = do
  initWindowUnmanaged 600 450 "raylib [core] example - first person camera"
  setTargetFPS 60
  disableCursor

  return $ Camera3D (Vector3 0 2 4) (Vector3 0 2 0) (Vector3 0 1 0) 70 CameraPerspective

mainLoop :: Camera3D -> IO Camera3D
mainLoop camera =
  drawing
    ( do
        clearBackground black
        drawFPS 10 20

        mode3D
          camera
          ( do
                drawPlane (Vector3 0 0 0) (Vector2 32 32) lightGray -- Draw ground
                drawCube (Vector3 (-16) 2.5 0) 1 5 32 blue -- blue awll
                drawCube (Vector3 16 2.5 0) 1 5 32 lime -- lime wall
                drawCube (Vector3 0 2.5 16) 32 5 1 red -- red wall
                drawCube (Vector3 0 2.5 (-16)) 32 5 1 orange -- orange wall
            --   drawCircle3D (Vector3 2 0 1) 2 (Vector3 0 0 0) 0 white
            --   drawLine3D (Vector3 3 (-1) 1) (Vector3 1 1 1) white
            --   drawLine3D (Vector3 4 2 2) (Vector3 1 (-1) 1) white
            --   drawCubeWiresV (Vector3 (-2) 0 0) (Vector3 1 1 1) white
          )
    )
    >> do
        mw <- getMouseWheelMove
        isLeft <- isKeyDown KeyLeft
        isRight <- isKeyDown KeyRight
        isUp <- isKeyDown KeyUp
        isDown <- isKeyDown KeyDown
        isW <- isKeyDown KeyW
        isA <- isKeyDown KeyA
        isS <- isKeyDown KeyS
        isD <- isKeyDown KeyD
        let cam = if isLeft then Vector3 (-0.1) 0 0 else Vector3 0 0 0
            cam' = if isRight then Vector3 0.1 0 0 + cam else cam
            cam'' = if isDown then Vector3 0 0.1 0 + cam' else cam'
            cam''' = if isUp then Vector3 0 (-0.1) 0 + cam'' else cam''
            pos = if isW then Vector3 0.5 0 0 else Vector3 0 0 0
            pos' = if isS then Vector3 (-0.5) 0 0 + pos else pos
            pos'' = if isD then Vector3 0 0.5 0 + pos' else pos'
            pos''' = if isA then Vector3 0 (-0.5) 0 + pos'' else pos''
        md <- getMouseDelta
        return $ updateCameraPro camera pos''' (cam''' * 20) mw
    -- >> updateCamera camera CameraModeFirstPerson

shouldClose :: Camera3D -> IO Bool
shouldClose _ = windowShouldClose

teardown :: Camera3D -> IO ()
teardown _ = closeWindow Nothing

raylibApplication 'startup 'mainLoop 'shouldClose 'teardown
