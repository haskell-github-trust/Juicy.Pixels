{-# LANGUAGE FlexibleContexts #-}
-- TiffDefaultTags.hs: SamplesPerPixel, RowsPerStrip and Compression have a
-- default value in the TIFF 6.0 specification, so files without them are
-- valid (Pillow writes no SamplesPerPixel for images with one channel).
--
-- Every image is built twice, in little and in big endian.
module Main where

import qualified Data.ByteString as B
import qualified Data.Vector.Storable as VS
import           Data.Bits (shiftR)
import           Data.Word
import           System.Exit (exitFailure, exitSuccess)
import           Codec.Picture

data Endian = Little | Big deriving Show

bytes :: Endian -> Int -> Word32 -> [Word8]
bytes endian count v = case endian of
    Little -> little
    Big    -> reverse little
  where little = [fromIntegral $ v `shiftR` (8 * i) | i <- [0 .. count - 1]]

-- | Tag, size in bytes of one value (2: short, 4: long), values.
type Field = (Word32, Int, [Word32])

-- | One strip after the header, the directory, then the long values.
tiff :: Endian -> [Field] -> [Word8] -> B.ByteString
tiff endian fields strip = B.pack $
    header ++ strip ++ short (length fields) ++ concat entries ++ long 0
           ++ concat blobs
  where
    short v = bytes endian 2 $ fromIntegral v
    long v = bytes endian 4 $ fromIntegral (v :: Int)
    order = case endian of { Little -> 0x49; Big -> 0x4D }
    header = [order, order] ++ short (42 :: Int) ++ long ifdStart
    ifdStart = 8 + length strip
    blobStart = ifdStart + 2 + 12 * length fields + 4
    (entries, blobs) = unzip $ go blobStart fields
    go _ [] = []
    go at ((tag, size, values) : rest) = (entry, blob) : go (at + length blob) rest
      where
        raw = concatMap (bytes endian size) values
        (inline, blob) | length raw <= 4 = (take 4 $ raw ++ [0, 0, 0, 0], [])
                       | otherwise = (long at, raw)
        entry = bytes endian 2 tag
             ++ short (if size == 2 then 3 else 4 :: Int)
             ++ long (length values) ++ inline

-- | A 4x3 image with all the tags, the strip starts right after the header.
fieldsOf :: Word32 -> [Word32] -> Int -> [Field]
fieldsOf photometric bits stripSize =
    [ (256, 4, [4]), (257, 4, [3])
    , (258, 2, bits)
    , (259, 2, [1])
    , (262, 2, [photometric])
    , (273, 4, [8])
    , (277, 2, [fromIntegral $ length bits])
    , (278, 4, [3])
    , (279, 4, [fromIntegral stripSize]) ]

without :: [Word32] -> [Field] -> [Field]
without tags = filter $ \(tag, _, _) -> tag `notElem` tags

gray, rgb :: [Word8]
gray = [10, 20 .. 120]
rgb = [7, 14 .. 252]

decodesTo :: [Word8] -> B.ByteString -> Bool
decodesTo expected file = case decodeTiff file of
    Right (ImageY8 img)    -> check img
    Right (ImageRGB8 img)  -> check img
    Right (ImageY16 img)   -> check img
    Right (ImageRGB16 img) -> check img
    _ -> False
  where
    check img = (imageWidth img, imageHeight img) == (4, 3)
        && map fromIntegral (VS.toList $ imageData img) == map toInteger expected

tests :: Endian -> [(String, Bool)]
tests endian =
    [ ("all tags",           decodesTo gray $ gray8 [])
    , ("no SamplesPerPixel", decodesTo gray $ gray8 [277])
    , ("no RowsPerStrip",    decodesTo gray $ gray8 [278])
    , ("no Compression",     decodesTo gray $ gray8 [259])
    , ("RGB without the three tags", decodesTo rgb $
        tiff endian (without [259, 277, 278] $ fieldsOf 2 [8, 8, 8] 36) rgb)
    , ("palette without SamplesPerPixel", decodesTo (concatMap (replicate 3) gray) $
        tiff endian (without [277] (fieldsOf 3 [8] 12) ++ [(320, 2, ramp)]) gray)
    , ("16 bits without SamplesPerPixel", decodesTo gray $
        tiff endian (without [277] gray16) wide)
    -- not readable, but neither an exception nor an endless loop
    , ("JPEG compression is refused", isLeft . decodeTiff $
        tiff endian ((259, 2, [6]) : without [259, 277] (fieldsOf 1 [8] 12)) gray)
    , ("no rows at all", isEmpty . decodeTiff $
        tiff endian ((257, 4, [0]) : without [257, 278] (fieldsOf 1 [8] 0)) [])
    ]
  where
    gray8 tags = tiff endian (without tags $ fieldsOf 1 [8] 12) gray
    gray16 = fieldsOf 1 [16] 24
    wide = concatMap (bytes endian 2 . fromIntegral) gray
    ramp = concat $ replicate 3 [0 .. 255]
    isLeft = either (const True) (const False)
    isEmpty = either (const False) ((== 0) . VS.length . imageData . convertRGB8)

main :: IO ()
main = do
    results <- sequence
        [ do putStrLn $ show endian ++ ", " ++ name ++ ": " ++ (if ok then "PASS" else "FAIL")
             return ok
        | endian <- [Little, Big], (name, ok) <- tests endian ]
    if and results then exitSuccess else exitFailure
