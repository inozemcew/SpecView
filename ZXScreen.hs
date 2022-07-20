module ZXScreen ( ZXScreen
                , ZXScreens
                , readZXScreen
                , zxScrW
                , zxScrH
                ) where

import qualified Data.ByteString as B
import qualified Data.Vector as V
import Data.Bits

type ZXScreen = V.Vector Int
type ZXScreens = (ZXScreen, ZXScreen)

zxScrW :: Int
zxScrW = 256
zxScrH :: Int
zxScrH = 192

readZXScreen :: B.ByteString -> (ZXScreen, ZXScreen)
readZXScreen bs = (makeScreen False, makeScreen True)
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
        
