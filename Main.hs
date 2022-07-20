{-# LANGUAGE OverloadedStrings #-}
module Main where

import ZXScreen

import SDL
import SDL.Raw(setWindowSize, getWindowFlags)
import SDL.Raw.Enum
import qualified SDL.Internal.Types as RT
import System.Environment(getArgs)
import System.Console.GetOpt
import System.Directory(doesFileExist, getFileSize)
import System.FilePath(isExtensionOf)
import qualified Control.Monad.State as M
import qualified Data.ByteString as B
import qualified Data.Vector as V
import Data.Bits
import Data.Word(Word8, Word16, Word32)
import Data.Maybe(isJust)
import Foreign.Ptr(Ptr, castPtr, plusPtr)
import Foreign.Marshal.Array(pokeArray)
import Foreign.Storable(pokeElemOff)
import qualified Control.Monad.Trans.Maybe as M


data Options = Options 
    { optHelp :: Bool 
    , optSize :: String
    , optStrict :: Bool
    } deriving (Eq, Show)

defaultOptions = Options 
    { optHelp = False
    , optSize = "3"
    , optStrict = True
    }

optDefs :: [ OptDescr (M.State Options () ) ]
optDefs = [ Option "h?" ["help","info"] (NoArg (M.modify $ \x -> x{optHelp = True})) "Print this help message"
          , Option "s" ["size"] (ReqArg (\s -> M.modify $ \x -> x{optSize = s}) "SIZE(1-4)") "Initial size factor"
          , Option "n" ["non-strict"] (NoArg (M.modify $ \x -> x{optStrict = False})) "Allow files larger than 6912 bytes or non `.scr` extension"
          ]

main :: IO ()
main = do
    args <- getArgs 
    let (o, p, e) = getOpt RequireOrder optDefs args
    let opts = M.execState (sequence_ o) defaultOptions
    let needHelp = optHelp opts || (not.null) e || null p
    f_names <- M.filterM (checkFile $ optStrict opts) p
    if needHelp || null f_names
        then
            putStrLn $ usageInfo "Program help" optDefs
        else do
            files <- mapM B.readFile f_names
            let im_factor = let vs = reads (optSize opts); v = fst $ head vs in if null vs || v<1 || v>4 then 3 else v
            doShow files im_factor

flash_timeout = 400
    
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
    let initialSize = V2 (fromIntegral $ 256*im_factor) (fromIntegral $ 192*im_factor)
    let screens = map readZXScreen files
    surfaces <- makeSurface im_factor $ head screens
    window <- createWindow "ZX-Spectrum screens viewer" defaultWindow {windowResizable = True, windowInitialSize = initialSize}
    t <- ticks
    M.execStateT (mainLoop t) $ NewShowState screens surfaces 0 im_factor False window
    destroyWindow window

mainLoop :: Word32 -> M.StateT ShowState IO ()
mainLoop o_time = do
    event <- maybe [] (:[]) <$> waitEventTimeout (fromIntegral flash_timeout)
    events <- pollEvents
    quitNow <- or <$> mapM handleEvent (event ++ events)
    c_time <- ticks
    n_time <- if (c_time - o_time >= flash_timeout) 
                then do
                    M.modify $ \x -> x{ showStateFlash = not $ showStateFlash x }
                    doDraw
                    return c_time
                else
                    return o_time
    M.unless quitNow $ mainLoop n_time
    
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

pixel_format = RGB444

makeSurface :: M.MonadIO m => Int -> ZXScreens -> m(Surface, Surface)
makeSurface m_factor (scr1, scr2) = do
    s1 <- doCreateRGBSurface
    s2 <- doCreateRGBSurface
    screenToSurface m_factor s1 scr1
    screenToSurface m_factor s2 scr2
    return (s1, s2)
        where 
            doCreateRGBSurface = createRGBSurface (V2 (v2 zxScrW) (v2 zxScrH)) pixel_format
            v2 x = fromIntegral $ x * m_factor
            
screenToSurface ::M.MonadIO m => Int -> Surface -> ZXScreen -> m ()
screenToSurface m_factor surface screen = do
    let y_step = (zxScrW + 3) `div` 4 * 4 * m_factor
    lockSurface surface
    p <- castPtr <$> surfacePixels surface
    M.forM_ [ (x, y) | y <- [0 .. zxScrH - 1], x <- [0 .. zxScrW - 1] ]  $ \(x,y) -> do 
        let b' = screen V.! (y * zxScrW + x)
        let xy = x * m_factor + y * m_factor * y_step
        let m = m_factor - 1 in M.forM_ [(w,h) | h <- [0 .. m], w <- [0 .. m] ] $ \(w,h) -> do
            let b = if h > 0 && h == m then convert_s_table V.! b' else convert_table V.! b'
            M.liftIO $ pokeElemOff p (xy+h*y_step+w) b
    unlockSurface surface
        where
            convert_table = V.fromList [b*y+g*16*y+r*256*y | y<-[12,15], g <-[0,1],r<-[0,1], b<-[0,1]] :: V.Vector Word16
            convert_s_table = V.fromList [b*y+g*16*y+r*256*y | y<-[9,12], g <-[0,1],r<-[0,1], b<-[0,1]] :: V.Vector Word16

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

checkFile :: Bool -> String -> IO Bool
checkFile strict f_name = do 
    c <- M.runMaybeT $ do
        e <- M.lift (doesFileExist f_name) 
        M.guard e
        s <- M.lift $ getFileSize f_name
        M.guard (s>=6912)
        M.guard (not strict || s == 6912)
        M.guard (not strict || isExtensionOf "scr" f_name)
    maybe f_error (const $ return True) c
        where 
            f_error = do 
                putStrLn $ "File is incorrect ZX-Screen: " ++ f_name
                return False
