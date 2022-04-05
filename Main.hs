{-# LANGUAGE OverloadedStrings #-}
module Main where

import SDL
import System.Environment(getArgs)
import System.Console.GetOpt
import qualified Control.Monad.State as M
import qualified Data.ByteString as B
import Data.Bits
import Data.Word(Word8, Word16)
import Foreign.Ptr(Ptr, castPtr, plusPtr)
import Foreign.Marshal.Array(pokeArray)

data Options = Options {
    optHelp :: Bool 
} deriving (Eq, Show)

defaultOptions = Options { 
    optHelp = False
}

optDefs :: [ OptDescr (M.State Options () ) ]
optDefs = [ Option "h?" ["help","info"] (NoArg (M.modify $ \x -> x{optHelp = True})) "Print this help message"
          ]

main :: IO ()
main = do
    args <- getArgs 
    let (o, p, e) = getOpt RequireOrder optDefs args
    let opts = M.execState (sequence_ o) defaultOptions
    let needHelp = optHelp opts || (not.null) e || null p
    if needHelp
       then
            putStrLn $ usageInfo "Program help" optDefs
       else do
            files <- mapM B.readFile p
            doShow files

type ZXScreen = [[Word8]] 
type ZXScreens = (ZXScreen, ZXScreen)
pixel_format = RGB444
    
data ShowState = NewShowState { showStateScreens :: [ZXScreens]
                              , showStateSurfaces :: (Surface,Surface)
                              , showStateIndex :: Int
                              , showStateFactor :: Int
                              , showStateFlash :: Bool
                              , showStateWindow :: Window
                              }

doShow :: [B.ByteString] -> IO ()
doShow files = do
    initializeAll
    let im_factor = 3
    let screens = map readScreen files
    surfaces <- makeSurface im_factor $ head screens
    window <- createWindow "ZX-Spectrum screens viewer" defaultWindow {windowResizable = True, windowInitialSize = V2 768 576}
    M.execStateT mainLoop $ NewShowState screens surfaces 0 im_factor False window
    destroyWindow window

readScreen :: B.ByteString -> (ZXScreen, ZXScreen)
readScreen bs = (makeScreen False, makeScreen True)
    where
        (pixels, attrs) = B.splitAt 6144 bs
        pixel x y = B.index pixels $ x + 256 * (y .&. 7) + 32 * (7 .&. shiftR y 3) + 2048 * shiftR y 6
        attr x y = B.index attrs $ x + 32 * (7 .&. shiftR y 3) + 256 * shiftR y 6
        makeScreen:: Bool -> [[Word8]]
        makeScreen flash = [ [ b + (if testBit v s `xor` (f .&. flash) then i else p)
                             | x <- [0..31]
                             , s <- [7,6..0]
                             , let a = attr x y
                             , let v = pixel x y
                             , let (f, b, p, i) = (testBit a 7, 8 .&. shiftR a 3, 7 .&. shiftR a 3, 7 .&. a)
                             ] | y <- [0..191]
                           ]

makeSurface :: Int -> ZXScreens -> IO (Surface, Surface)
makeSurface m_factor (scr1, scr2) = do
    s1 <- doCreateRGBSurface
    s2 <- doCreateRGBSurface
    screenToSurface s1 scr1
    screenToSurface s2 scr2
    return (s1, s2)
        where 
            doCreateRGBSurface = createRGBSurface (V2 (fromIntegral w) (fromIntegral h) ) pixel_format
            screenToSurface :: Surface -> ZXScreen -> IO ()
            screenToSurface surface screen = do
                (ps, _) <- pixelFormatToMasks pixel_format
                let pixel_size = (fromIntegral ps + 7) `div` 8
                let w' = fromIntegral $ (w+3) `div` 4 * 4
                lockSurface surface
                p <- castPtr <$> surfacePixels surface

                let pixel_data = zip [0..] $ concatMap (replicate m_factor) [concatMap (replicate m_factor)  l | l <- screen]
                M.forM_ pixel_data $ \(i,l) -> pokeArray (p `plusPtr` (i*w'*pixel_size) ) $ convertLine i l
                unlockSurface surface
                
            (w, h) = (256*m_factor, 192*m_factor)
            convert_table = [b*y+g*16*y+r*256*y | y<-[12,15], g <-[0,1],r<-[0,1], b<-[0,1]] :: [Word16]
            convert_s_table = [b*y+g*16*y+r*256*y | y<-[9,12], g <-[0,1],r<-[0,1], b<-[0,1]] :: [Word16]
            convertLine i l =  map (if i `mod` m_factor == 1 then (convert_table!!) else (convert_s_table!!)) $ map fromIntegral l


mainLoop :: M.StateT ShowState IO ()
mainLoop = do
    events <- M.liftM2 (:) waitEvent pollEvents
    quitNow <- or <$> mapM handleEvent events
    M.unless quitNow mainLoop
    
handleEvent :: Event -> M.StateT ShowState IO Bool
handleEvent event = 
    case eventPayload event of
        KeyboardEvent keyboardEvent ->
            if keyboardEventKeyMotion keyboardEvent == Pressed then
                if keysymKeycode (keyboardEventKeysym keyboardEvent) == KeycodeSpace
                   then do
                       doDraw
                       return False
                   else 
                        return $ keysymKeycode (keyboardEventKeysym keyboardEvent) `elem` [KeycodeQ, KeycodeEscape]
                else return False
        QuitEvent ->
            return True
        WindowExposedEvent ed -> do
            doDraw 
            return False
        _ -> 
            return False

doDraw :: M.StateT ShowState IO ()    
doDraw = do
    state <- M.get
    let w = showStateWindow state
    let (s1, s2) = showStateSurfaces state
    let f = showStateFlash state
    let p = if f then s1 else s2
    s <- getWindowSurface w
    surfaceBlitScaled p Nothing s Nothing
    updateWindowSurface w
