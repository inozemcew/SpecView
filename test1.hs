{-# LANGUAGE OverloadedStrings #-}
module Main where

import SDL
import Linear (V4(..), V2(..))
import Control.Monad 
import qualified Control.Monad.Trans.State as T
import Control.Monad.Trans(lift)
import System.Random
import Foreign.Ptr(Ptr, castPtr, plusPtr)
import Foreign.Storable(pokeElemOff)
import Foreign.Marshal.Array(pokeArray)
import Foreign.Marshal.Utils(fillBytes)
import Data.Word
import qualified Data.Vector.Storable as VS

main :: IO ()
main = do
    initializeAll
    window <- createWindow "My SDL Application" defaultWindow {windowResizable = True, windowInitialSize = V2 768 576}
    picture <- createPicture
    let renderer = undefined
    T.execStateT appLoop (window, picture)
    destroyWindow window
    
createPicture :: IO Surface
createPicture = do
    
    let format = RGB444
    (ps, _) <- pixelFormatToMasks format
    let pixel_size = (fromIntegral ps + 7) `div` 8
    
    s <- createRGBSurface (V2 (fromIntegral w) (fromIntegral h) ) format
    let w' = fromIntegral $ (w+3) `div` 4 * 4
    lockSurface s
    p <- castPtr <$> surfacePixels s
    let pixel_data = zip [0..] $ concatMap (replicate m_factor) [concatMap (replicate m_factor)  l | l <- screen]
    forM_ pixel_data $ \(i,l) -> pokeArray (p `plusPtr` (i*w'*pixel_size) ) $ convertLine i l
    --let line = concatMap (replicate (w' `div` 16))  ([b+g*16+r*256+y*0x333 | g <-[0,12],r<-[0,12], b<-[0,12],y<-[0,1]] :: [Word16])
    --forM_ [0..fromIntegral h - 1] $ \i -> pokeArray (p `plusPtr`  (w' * i * pixel_size) ) line 
    unlockSurface s
    return s
        where
            screen = [[x `div` 16| x<- [0..255]] | y<-[0..191]]
            m_factor = 3
            (w, h) = (256*m_factor, 192*m_factor)
            convert_table = [b*y+g*16*y+r*256*y | g <-[0,1],r<-[0,1], b<-[0,1],y<-[12,15]] :: [Word16]
            convert_s_table = [b*y+g*16*y+r*256*y | g <-[0,1],r<-[0,1], b<-[0,1],y<-[8,11]] :: [Word16]
            convertLine i l =  map (if i `mod` m_factor /= 0 then (convert_table!!) else (convert_s_table!!)) l
    
type Env = (Window, Surface)

appLoop :: T.StateT Env IO ()
appLoop = do
    events <- liftM2 (:) waitEvent pollEvents
    quitNow <- or <$> mapM handleEvent events
    unless quitNow appLoop 
    
handleEvent :: Event -> T.StateT Env IO Bool
handleEvent event = 
    case eventPayload event of
        KeyboardEvent keyboardEvent ->
            if keyboardEventKeyMotion keyboardEvent == Pressed then
                if keysymKeycode (keyboardEventKeysym keyboardEvent) == KeycodeSpace
                   then do
                       doDraw2
                       return False
                   else 
                        return $ keysymKeycode (keyboardEventKeysym keyboardEvent) `elem` [KeycodeQ, KeycodeEscape]
                else return False
        QuitEvent ->
            return True
        WindowExposedEvent ed -> do
            doDraw2 
            return False
        _ -> 
            return False
{-            
doDraw :: T.StateT Env IO ()
doDraw = do
    (window, renderer) <- T.get
    rendererDrawColor renderer $= V4 0 0 255 255
    clear renderer
    rendererDrawColor renderer $= V4 255 255 255 255
    V2 w h <- get $ windowSize window
    forM_ [1,3..w] $ \x -> do 
        drawLine renderer (P (V2 0 0)) (P (V2 x h))
        drawLine renderer (P (V2 x 0)) (P (V2 w h))
    present renderer
-}
doDraw2 :: T.StateT Env IO ()
doDraw2 = do
    (window, _) <- T.get
    surface <- getWindowSurface window
    V2 w h  <- surfaceDimensions surface
    lockSurface surface
    p <- surfacePixels surface
    --g <- lift $ newStdGen
    --lift $ pokeArray p' $ take (fromIntegral(w*h)) $ (randoms g :: [Word32])
    let w' = fromIntegral w
    forM_ [0..fromIntegral h - 1] $ \i -> lift $ do
        r <- randomIO
        let p' = plusPtr p (w'*i*4) :: Ptr Word32
        forM_ [0..w'] $ \j -> pokeElemOff p' j r
        --fillBytes p' r (w' * 4)
    unlockSurface surface
    updateWindowSurface window
    
doDraw3 :: T.StateT Env IO ()    
doDraw3 = do
    (w, p) <- T.get
    s <- getWindowSurface w
    surfaceBlitScaled p Nothing s Nothing
    updateWindowSurface w
    
