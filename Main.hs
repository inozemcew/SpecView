{-# LANGUAGE OverloadedStrings #-}
module Main where

import SDL
import SDL.Raw(setWindowSize, getWindowFlags)
import SDL.Raw.Enum
import qualified SDL.Internal.Types as RT
import System.Environment(getArgs)
import System.Console.GetOpt
import qualified Control.Monad.State as M
import qualified Data.ByteString as B
import qualified Data.Vector as V
import Data.Bits
import Data.Word(Word8, Word16)
import Foreign.Ptr(Ptr, castPtr, plusPtr)
import Foreign.Marshal.Array(pokeArray)
import Foreign.Storable(pokeElemOff)

data Options = Options 
    { optHelp :: Bool 
    , optSize :: String
    } deriving (Eq, Show)

defaultOptions = Options 
    { optHelp = False
    , optSize = "3"
    }

optDefs :: [ OptDescr (M.State Options () ) ]
optDefs = [ Option "h?" ["help","info"] (NoArg (M.modify $ \x -> x{optHelp = True})) "Print this help message"
          , Option "s" ["size"] (ReqArg (\s -> M.modify $ \x -> x{optSize = s}) "SIZE(1-4)") "Initial size factor"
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
            let im_factor = let vs = reads (optSize opts); v = fst $ head vs in if null vs || v<1 || v>4 then 3 else v
            doShow files im_factor

type ZXScreen = V.Vector Int
type ZXScreens = (ZXScreen, ZXScreen)
pixel_format = RGB444
    
data ShowState = NewShowState { showStateScreens :: [ZXScreens]
                              , showStateSurfaces :: (Surface,Surface)
                              , showStateIndex :: Int
                              , showStateFactor :: Int
                              , showStateFlash :: Bool
                              , showStateWindow :: Window
                              }

doShow :: [B.ByteString] -> Int -> IO ()
doShow files  im_factor = do
    initializeAll
    --let im_factor = 3
    let initialSize = V2 (fromIntegral $ 256*im_factor) (fromIntegral $ 192*im_factor)
    let screens = map readScreen files
    surfaces <- makeSurface im_factor $ head screens
    window <- createWindow "ZX-Spectrum screens viewer" defaultWindow {windowResizable = True, windowInitialSize = initialSize}
    M.execStateT mainLoop $ NewShowState screens surfaces 0 im_factor False window
    destroyWindow window

readScreen :: B.ByteString -> (ZXScreen, ZXScreen)
readScreen bs = (makeScreen False, makeScreen True)
    where
        (pixels, attrs) = B.splitAt 6144 bs
        pixel x y = B.index pixels $ x + 256 * (y .&. 7) + 32 * (7 .&. shiftR y 3) + 2048 * shiftR y 6
        attr x y = B.index attrs $ x + 32 * (7 .&. shiftR y 3) + 256 * shiftR y 6
        makeScreen:: Bool -> ZXScreen
        makeScreen flash = V.generate 0xc000 $ makePixel flash
        makePixel flash offset = fromIntegral $ b + (if testBit v (7 - s) `xor` (f .&. flash) then i else p)
            where
                (y, x') = offset `divMod` 256
                (x, s) = x' `divMod` 8
                a = attr x y
                v = pixel x y
                (f, b, p, i) = (testBit a 7, 8 .&. shiftR a 3, 7 .&. shiftR a 3, 7 .&. a)
        
makeSurface :: M.MonadIO m => Int -> ZXScreens -> m(Surface, Surface)
makeSurface m_factor (scr1, scr2) = do
    s1 <- doCreateRGBSurface
    s2 <- doCreateRGBSurface
    screenToSurface s1 scr1
    screenToSurface s2 scr2
    return (s1, s2)
        where 
            (w, h) = (256, 192)
            doCreateRGBSurface = createRGBSurface (V2 (fromIntegral $ w * m_factor) (fromIntegral $ h * m_factor) ) pixel_format
            screenToSurface ::M.MonadIO m => Surface -> ZXScreen -> m ()
            screenToSurface surface screen = do
                (ps, _) <- pixelFormatToMasks pixel_format
                let pixel_size = (fromIntegral ps + 7) `div` 8
                let w' = fromIntegral $ (w+3) `div` 4 * 4
                let y_step = w' * m_factor
                
                lockSurface surface
                p <- castPtr <$> surfacePixels surface
                M.forM_ [ (x, y) | y<-[0..191], x<-[0..255]]  $ \(x,y) -> do 
                    let b' = screen V.! (y*256+x)
                    let xy = x*m_factor + y*m_factor*y_step
                    M.forM_ [(w,h) | h <- [0..m_factor-1], w <- [0..m_factor-1] ] $ \(w,h) -> do
                        let b = if h > 0 && h == m_factor - 1 then convert_s_table !! b' else convert_table !! b'
                        M.liftIO $ pokeElemOff p (xy+h*y_step+w) b
                unlockSurface surface
                
            convert_table = [b*y+g*16*y+r*256*y | y<-[12,15], g <-[0,1],r<-[0,1], b<-[0,1]] :: [Word16]
            convert_s_table = [b*y+g*16*y+r*256*y | y<-[9,12], g <-[0,1],r<-[0,1], b<-[0,1]] :: [Word16]

mainLoop :: M.StateT ShowState IO ()
mainLoop = do
    events <- M.liftM2 (:) waitEvent pollEvents
    quitNow <- or <$> mapM handleEvent events
    M.unless quitNow mainLoop
    
handleEvent :: Event -> M.StateT ShowState IO Bool
handleEvent event = 
    case eventPayload event of
        KeyboardEvent keyboardEvent ->
            if keyboardEventKeyMotion keyboardEvent == Pressed 
               then
                    case keysymKeycode (keyboardEventKeysym keyboardEvent) of
                        KeycodeSpace -> do
                            doDraw
                            return False
                        KeycodeQ -> return True
                        KeycodeEscape -> return True
                        Keycode1 -> do
                            changeMFactor 1
                            return False
                        Keycode2 -> do
                            changeMFactor 2
                            return False
                        Keycode3 -> do
                            changeMFactor 3
                            return False
                        Keycode4 -> do
                            changeMFactor 4
                            return False
                        KeycodeLeft -> do
                            prevImage
                            return False
                        KeycodeRight -> do
                            nextImage
                            return False
                        _ -> return False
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
    let window = showStateWindow state
    let (s1, s2) = showStateSurfaces state
    let f = showStateFlash state
    let factor = fromIntegral $ showStateFactor state
    let p = if f then s1 else s2
    s <- getWindowSurface window
    surfaceFillRect s Nothing $ V4 0 0 0 255
    V2 w h <- surfaceDimensions s
    let (x, y) = ((w - 256*factor) `div` 2, (h - 192*factor) `div` 2)
    surfaceBlit p Nothing s (Just $ P $ V2 x y)
    updateWindowSurface window
    
changeMFactor :: Int -> M.StateT ShowState IO ()
changeMFactor new_factor = do
    M.modify $ \x -> x { showStateFactor = new_factor }
    replaceSurface
    
replaceSurface :: M.StateT ShowState IO ()
replaceSurface = do
    state <- M.get
    let (os1, os2) = showStateSurfaces state
    let i = showStateIndex state
    let scr = showStateScreens state !! i
    let factor = showStateFactor state
    freeSurface os1
    freeSurface os2
    ns <- makeSurface factor scr
    let RT.Window window = showStateWindow state
    flags <- getWindowFlags window
    M.unless (flags .&. SDL_WINDOW_MAXIMIZED /=0) $ setWindowSize window (fromIntegral $ 256*factor) (fromIntegral $ 192*factor)
    M.modify $ \x -> x{ showStateSurfaces = ns }
    doDraw

nextImage :: M.StateT ShowState IO ()
nextImage = do
    M.modify $ \x -> let i = showStateIndex x in if  i < length (showStateScreens x) - 1  then x{ showStateIndex = i+1 } else x
    replaceSurface

prevImage :: M.StateT ShowState IO ()
prevImage = do
    M.modify $ \x -> let i = showStateIndex x in if i > 0 then x{ showStateIndex = i-1 } else x
    replaceSurface
