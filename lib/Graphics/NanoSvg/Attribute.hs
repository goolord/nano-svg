{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Graphics.NanoSvg.Attribute
-- Copyright   : (c) 2026 goolord
-- License     : MIT
--
-- Parsers for individual SVG attribute values. Each accepts surrounding
-- whitespace, and returns 'Nothing' (or an empty or identity result) for
-- values it cannot read.
module Graphics.NanoSvg.Attribute
  ( parseNumber
  , parseNumberList
  , parsePoints
  , parseLength
  , parseOpacity
  , parsePath
  , parseTransform
  , parsePaint
  , parseColor
  )
where

import Control.Applicative (empty, many, optional, (<|>))
import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Char (digitToInt, isAsciiLower, isAsciiUpper, isDigit, isHexDigit, isSpace, toLower)
import Data.Fixed (mod')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Word (Word8)
import FlatParse.Basic qualified as F
import GHC.Float (double2Float)
import Graphics.NanoSvg.Types

type P = F.Parser ()

-- | Run a parser over a whole value with optional surrounding whitespace.
whole :: P a -> ByteString -> Maybe a
whole p s = case F.runParser (wsp *> p <* wsp <* F.eof) s of
  F.OK a _ -> Just a
  _ -> Nothing

-- | Run a parser over a prefix of a value, ignoring the rest.
prefix :: a -> P a -> ByteString -> a
prefix def p s = case F.runParser p s of
  F.OK a _ -> a
  _ -> def

wsp, sep :: P ()
wsp = F.skipMany (F.skipSatisfyAscii isSpace)
sep = F.skipMany (F.skipSatisfyAscii (\c -> isSpace c || c == ','))

sym :: Char -> P ()
sym c = F.skipSatisfyAscii (== c)

letter :: Char -> Bool
letter c = isAsciiLower c || isAsciiUpper c

letters :: P ByteString
letters = F.byteStringOf (F.skipSome (F.skipSatisfyAscii letter))

word :: P ByteString
word = lower <$> letters

lower :: ByteString -> ByteString
lower = BC.map toLower

-- | A finite number, as in @1@, @-.5@, @1.@ or @1.5e+2@.
parseNumber :: ByteString -> Maybe Float
parseNumber = whole number

number :: P Float
number = do
  neg <- minus
  int <- digits
  frac <- (sym '.' *> digits) <|> pure BS.empty
  guard (not (BS.null int && BS.null frac))
  -- An @e@ without digits after it belongs to a unit, as in @1em@.
  e <- (F.skipSatisfyAscii (\c -> c == 'e' || c == 'E') *> power) <|> pure 0
  -- Past 18 significant digits a Float cannot tell the difference, so the
  -- rest only shift the exponent, and the mantissa fits a Double exactly.
  let ds = BC.dropWhile (== '0') (int <> frac)
      sig = BS.take 18 ds
      k = e - BS.length frac + BS.length ds - BS.length sig
      m = BS.foldl' step 0 sig
  guard (m == 0 || k <= 40)
  let x
        | m == 0 || k < -80 = 0
        | k < 0 = double2Float (m / 10 ^ negate k)
        | otherwise = double2Float (m * 10 ^ k)
  guard (not (isInfinite x))
  pure (if neg then negate x else x)
  where
    minus = (True <$ sym '-') <|> (False <$ sym '+') <|> pure False
    digits = F.byteStringOf (F.skipMany (F.skipSatisfyAscii isDigit))
    step acc d = acc * 10 + fromIntegral (d - 0x30) :: Double
    power = do
      expNeg <- minus
      ds <- F.byteStringOf (F.skipSome (F.skipSatisfyAscii isDigit))
      let k = BS.foldl' expStep 0 ds
      pure (if expNeg then negate k else k :: Int)
    expStep acc d = min 9999 (acc * 10 + fromIntegral (d - 0x30))

-- | Numbers separated by whitespace or commas, up to the first non-number.
parseNumberList :: ByteString -> [Float]
parseNumberList = prefix [] numbers

-- | Coordinate pairs, as in @points@, up to the first incomplete pair.
parsePoints :: ByteString -> [Point]
parsePoints = prefix [] (sep *> many (Point <$> arg <*> arg))

-- | An opacity or percentage, clamped to [0, 1].
parseOpacity :: ByteString -> Maybe Float
parseOpacity v = clamp01 <$> (whole ((/ 100) <$> number <* sym '%') v <|> parseLength v)

clamp01 :: Float -> Float
clamp01 = max 0 . min 1

numbers :: P [Float]
numbers = sep *> many arg

arg :: P Float
arg = number <* sep

-- | A length in user units at 96 per inch. Relative units (@%@, @em@, @ex@)
-- give 'Nothing'.
parseLength :: ByteString -> Maybe Float
parseLength v = do
  (x, u) <- whole ((,) <$> number <*> (word <|> pure BS.empty)) v
  case u of
    "" -> Just x
    "px" -> Just x
    "pt" -> Just (x * 96 / 72)
    "pc" -> Just (x * 16)
    "in" -> Just (x * 96)
    "cm" -> Just (x * 96 / 2.54)
    "mm" -> Just (x * 96 / 25.4)
    _ -> Nothing

-- | The @d@ attribute as absolute segments, keeping those before any error.
parsePath :: ByteString -> [Segment]
parsePath = prefix [] (path 'M' (Point 0 0) (MoveTo (Point 0 0)) [])

-- | The rest of a path, given the command to repeat, the subpath start, the
-- previous segment and the segments so far in reverse.
path :: Char -> Point -> Segment -> [Segment] -> P [Segment]
path cmd !start !prev acc = do
  c <- sep *> ((F.satisfyAscii letter <* sep) <|> pure cmd)
  let rel = isAsciiLower c
      -- Arguments after a moveto are linetos, and a closepath returns to the start.
      next seg = case seg of
        MoveTo p -> path (if rel then 'l' else 'L') p seg (seg : acc)
        ClosePath -> path (if rel then 'm' else 'M') start seg (seg : acc)
        _ -> path c start seg (seg : acc)
  F.withOption (segment c start prev) next (pure (reverse acc))

-- | One command's segment, given the subpath start and the previous segment.
segment :: Char -> Point -> Segment -> P Segment
segment c start prev = case toLower c of
  'm' -> MoveTo <$> pt
  'z' -> pure ClosePath
  'l' -> LineTo <$> pt
  'h' -> LineTo . (\x -> Point (if rel then cx + x else x) cy) <$> arg
  'v' -> LineTo . (\y -> Point cx (if rel then cy + y else y)) <$> arg
  'c' -> CubicTo <$> pt <*> pt <*> pt
  's' -> CubicTo (case prev of CubicTo _ q _ -> reflect q; _ -> cur) <$> pt <*> pt
  'q' -> QuadTo <$> pt <*> pt
  't' -> QuadTo (case prev of QuadTo q _ -> reflect q; _ -> cur) <$> pt
  'a' -> ArcTo <$> (abs <$> arg) <*> (abs <$> arg) <*> arg <*> flag <*> flag <*> pt
  _ -> empty
  where
    cur@(Point cx cy) = case prev of
      MoveTo p -> p
      LineTo p -> p
      CubicTo _ _ p -> p
      QuadTo _ p -> p
      ArcTo _ _ _ _ _ p -> p
      ClosePath -> start
    reflect (Point x y) = Point (2 * cx - x) (2 * cy - y)
    rel = isAsciiLower c
    pt = (\x y -> if rel then Point (cx + x) (cy + y) else Point x y) <$> arg <*> arg
    -- Flags need no separator, as in @a1 1 0 00.5.5@.
    flag = (== '1') <$> F.satisfyAscii (\d -> d == '0' || d == '1') <* sep

-- | A @transform@ list, the rightmost acting first. Unknown functions are the
-- identity, and malformed syntax ends the list.
parseTransform :: ByteString -> Matrix
parseTransform = prefix identity (foldl' multiply identity <$> (sep *> many item))
  where
    item = do
      name <- letters <* wsp <* sym '('
      args <- numbers <* wsp <* sym ')' <* sep
      pure case (name, args) of
        ("matrix", [a, b, c, d, e, f]) -> Matrix a b c d e f
        ("translate", [x]) -> translate x 0
        ("translate", [x, y]) -> translate x y
        ("scale", [k]) -> Matrix k 0 0 k 0 0
        ("scale", [x, y]) -> Matrix x 0 0 y 0 0
        ("rotate", [a]) -> rotate a
        ("rotate", [a, x, y]) -> translate x y `multiply` rotate a `multiply` translate (-x) (-y)
        ("skewX", [a]) -> Matrix 1 0 (tan (radians a)) 1 0 0
        ("skewY", [a]) -> Matrix 1 (tan (radians a)) 0 1 0 0
        _ -> identity
    radians a = a * pi / 180
    rotate a = let r = radians a in Matrix (cos r) (sin r) (-sin r) (cos r) 0 0

-- | A @fill@ or @stroke@ value. @url()@ and @inherit@ give 'Nothing'.
parsePaint :: ByteString -> Maybe Paint
parsePaint v = case lower (BC.strip v) of
  "none" -> Just PaintNone
  "transparent" -> Just PaintNone
  "currentcolor" -> Just PaintCurrent
  _ -> PaintColor <$> parseColor v

-- | A @#rgb@, @#rgba@, @#rrggbb@ or @#rrggbbaa@ color; @rgb()@, @rgba()@,
-- @hsl()@ or @hsla()@ with comma or space separators; or a named color.
parseColor :: ByteString -> Maybe RGBA
parseColor = whole color

color :: P RGBA
color = (sym '#' *> hex) <|> do
  name <- word
  (sym '(' *> wsp *> function name <* wsp <* sym ')') <|> maybe empty pure (Map.lookup name namedColors)

hex :: P RGBA
hex = do
  ds <- F.byteStringOf (F.skipMany (F.skipSatisfyAscii isHexDigit))
  let at i = fromIntegral (digitToInt (BC.index ds i))
      short i = let v = at i in v * 16 + v
      wide i = at (2 * i) * 16 + at (2 * i + 1)
  case BS.length ds of
    3 -> pure (rgba (short 0) (short 1) (short 2) 0xFF)
    4 -> pure (rgba (short 0) (short 1) (short 2) (short 3))
    6 -> pure (rgba (wide 0) (wide 1) (wide 2) 0xFF)
    8 -> pure (rgba (wide 0) (wide 1) (wide 2) (wide 3))
    _ -> empty

function :: ByteString -> P RGBA
function = \case
  "rgb" -> rgbBody
  "rgba" -> rgbBody
  "hsl" -> hslBody
  "hsla" -> hslBody
  _ -> empty
  where
    rgbBody = do
      r <- channel
      g <- argSep *> channel
      b <- argSep *> channel
      a <- alpha
      pure (rgba r g b a)

    hslBody = do
      h <- number <* optional (F.byteString "deg")
      s <- argSep *> percent
      l <- argSep *> percent
      a <- alpha
      let (r, g, b) = hslToRgb h s l
      pure (rgba r g b a)

    argSep = wsp *> optional (F.skipSatisfyAscii (\c -> c == ',' || c == '/')) *> wsp
    scaled full = number >>= \x -> (x * full / 100 <$ sym '%') <|> pure x
    channel = round8 <$> scaled 255
    percent = clamp01 . (/ 100) <$> number <* optional (sym '%')
    alpha = (argSep *> (round8 . (255 *) . clamp01 <$> scaled 1)) <|> pure 0xFF

hslToRgb :: Float -> Float -> Float -> (Word8, Word8, Word8)
hslToRgb h s l = (round8 (255 * f 0), round8 (255 * f 8), round8 (255 * f 4))
  where
    a = s * min l (1 - l)
    f n =
      let k = mod' (n + h / 30) 12
       in l - a * max (-1) (min 1 (min (k - 3) (9 - k)))

round8 :: Float -> Word8
round8 x = fromIntegral (max 0 (min 255 (round x :: Int)))

-- | The 148 CSS named colors, excluding the paint keywords.
namedColors :: Map ByteString RGBA
namedColors =
  Map.fromList
    [ ("aliceblue", rgba 0xf0 0xf8 0xff 0xFF)
    , ("antiquewhite", rgba 0xfa 0xeb 0xd7 0xFF)
    , ("aqua", rgba 0x00 0xff 0xff 0xFF)
    , ("aquamarine", rgba 0x7f 0xff 0xd4 0xFF)
    , ("azure", rgba 0xf0 0xff 0xff 0xFF)
    , ("beige", rgba 0xf5 0xf5 0xdc 0xFF)
    , ("bisque", rgba 0xff 0xe4 0xc4 0xFF)
    , ("black", rgba 0x00 0x00 0x00 0xFF)
    , ("blanchedalmond", rgba 0xff 0xeb 0xcd 0xFF)
    , ("blue", rgba 0x00 0x00 0xff 0xFF)
    , ("blueviolet", rgba 0x8a 0x2b 0xe2 0xFF)
    , ("brown", rgba 0xa5 0x2a 0x2a 0xFF)
    , ("burlywood", rgba 0xde 0xb8 0x87 0xFF)
    , ("cadetblue", rgba 0x5f 0x9e 0xa0 0xFF)
    , ("chartreuse", rgba 0x7f 0xff 0x00 0xFF)
    , ("chocolate", rgba 0xd2 0x69 0x1e 0xFF)
    , ("coral", rgba 0xff 0x7f 0x50 0xFF)
    , ("cornflowerblue", rgba 0x64 0x95 0xed 0xFF)
    , ("cornsilk", rgba 0xff 0xf8 0xdc 0xFF)
    , ("crimson", rgba 0xdc 0x14 0x3c 0xFF)
    , ("cyan", rgba 0x00 0xff 0xff 0xFF)
    , ("darkblue", rgba 0x00 0x00 0x8b 0xFF)
    , ("darkcyan", rgba 0x00 0x8b 0x8b 0xFF)
    , ("darkgoldenrod", rgba 0xb8 0x86 0x0b 0xFF)
    , ("darkgray", rgba 0xa9 0xa9 0xa9 0xFF)
    , ("darkgreen", rgba 0x00 0x64 0x00 0xFF)
    , ("darkgrey", rgba 0xa9 0xa9 0xa9 0xFF)
    , ("darkkhaki", rgba 0xbd 0xb7 0x6b 0xFF)
    , ("darkmagenta", rgba 0x8b 0x00 0x8b 0xFF)
    , ("darkolivegreen", rgba 0x55 0x6b 0x2f 0xFF)
    , ("darkorange", rgba 0xff 0x8c 0x00 0xFF)
    , ("darkorchid", rgba 0x99 0x32 0xcc 0xFF)
    , ("darkred", rgba 0x8b 0x00 0x00 0xFF)
    , ("darksalmon", rgba 0xe9 0x96 0x7a 0xFF)
    , ("darkseagreen", rgba 0x8f 0xbc 0x8f 0xFF)
    , ("darkslateblue", rgba 0x48 0x3d 0x8b 0xFF)
    , ("darkslategray", rgba 0x2f 0x4f 0x4f 0xFF)
    , ("darkslategrey", rgba 0x2f 0x4f 0x4f 0xFF)
    , ("darkturquoise", rgba 0x00 0xce 0xd1 0xFF)
    , ("darkviolet", rgba 0x94 0x00 0xd3 0xFF)
    , ("deeppink", rgba 0xff 0x14 0x93 0xFF)
    , ("deepskyblue", rgba 0x00 0xbf 0xff 0xFF)
    , ("dimgray", rgba 0x69 0x69 0x69 0xFF)
    , ("dimgrey", rgba 0x69 0x69 0x69 0xFF)
    , ("dodgerblue", rgba 0x1e 0x90 0xff 0xFF)
    , ("firebrick", rgba 0xb2 0x22 0x22 0xFF)
    , ("floralwhite", rgba 0xff 0xfa 0xf0 0xFF)
    , ("forestgreen", rgba 0x22 0x8b 0x22 0xFF)
    , ("fuchsia", rgba 0xff 0x00 0xff 0xFF)
    , ("gainsboro", rgba 0xdc 0xdc 0xdc 0xFF)
    , ("ghostwhite", rgba 0xf8 0xf8 0xff 0xFF)
    , ("gold", rgba 0xff 0xd7 0x00 0xFF)
    , ("goldenrod", rgba 0xda 0xa5 0x20 0xFF)
    , ("gray", rgba 0x80 0x80 0x80 0xFF)
    , ("green", rgba 0x00 0x80 0x00 0xFF)
    , ("greenyellow", rgba 0xad 0xff 0x2f 0xFF)
    , ("grey", rgba 0x80 0x80 0x80 0xFF)
    , ("honeydew", rgba 0xf0 0xff 0xf0 0xFF)
    , ("hotpink", rgba 0xff 0x69 0xb4 0xFF)
    , ("indianred", rgba 0xcd 0x5c 0x5c 0xFF)
    , ("indigo", rgba 0x4b 0x00 0x82 0xFF)
    , ("ivory", rgba 0xff 0xff 0xf0 0xFF)
    , ("khaki", rgba 0xf0 0xe6 0x8c 0xFF)
    , ("lavender", rgba 0xe6 0xe6 0xfa 0xFF)
    , ("lavenderblush", rgba 0xff 0xf0 0xf5 0xFF)
    , ("lawngreen", rgba 0x7c 0xfc 0x00 0xFF)
    , ("lemonchiffon", rgba 0xff 0xfa 0xcd 0xFF)
    , ("lightblue", rgba 0xad 0xd8 0xe6 0xFF)
    , ("lightcoral", rgba 0xf0 0x80 0x80 0xFF)
    , ("lightcyan", rgba 0xe0 0xff 0xff 0xFF)
    , ("lightgoldenrodyellow", rgba 0xfa 0xfa 0xd2 0xFF)
    , ("lightgray", rgba 0xd3 0xd3 0xd3 0xFF)
    , ("lightgreen", rgba 0x90 0xee 0x90 0xFF)
    , ("lightgrey", rgba 0xd3 0xd3 0xd3 0xFF)
    , ("lightpink", rgba 0xff 0xb6 0xc1 0xFF)
    , ("lightsalmon", rgba 0xff 0xa0 0x7a 0xFF)
    , ("lightseagreen", rgba 0x20 0xb2 0xaa 0xFF)
    , ("lightskyblue", rgba 0x87 0xce 0xfa 0xFF)
    , ("lightslategray", rgba 0x77 0x88 0x99 0xFF)
    , ("lightslategrey", rgba 0x77 0x88 0x99 0xFF)
    , ("lightsteelblue", rgba 0xb0 0xc4 0xde 0xFF)
    , ("lightyellow", rgba 0xff 0xff 0xe0 0xFF)
    , ("lime", rgba 0x00 0xff 0x00 0xFF)
    , ("limegreen", rgba 0x32 0xcd 0x32 0xFF)
    , ("linen", rgba 0xfa 0xf0 0xe6 0xFF)
    , ("magenta", rgba 0xff 0x00 0xff 0xFF)
    , ("maroon", rgba 0x80 0x00 0x00 0xFF)
    , ("mediumaquamarine", rgba 0x66 0xcd 0xaa 0xFF)
    , ("mediumblue", rgba 0x00 0x00 0xcd 0xFF)
    , ("mediumorchid", rgba 0xba 0x55 0xd3 0xFF)
    , ("mediumpurple", rgba 0x93 0x70 0xdb 0xFF)
    , ("mediumseagreen", rgba 0x3c 0xb3 0x71 0xFF)
    , ("mediumslateblue", rgba 0x7b 0x68 0xee 0xFF)
    , ("mediumspringgreen", rgba 0x00 0xfa 0x9a 0xFF)
    , ("mediumturquoise", rgba 0x48 0xd1 0xcc 0xFF)
    , ("mediumvioletred", rgba 0xc7 0x15 0x85 0xFF)
    , ("midnightblue", rgba 0x19 0x19 0x70 0xFF)
    , ("mintcream", rgba 0xf5 0xff 0xfa 0xFF)
    , ("mistyrose", rgba 0xff 0xe4 0xe1 0xFF)
    , ("moccasin", rgba 0xff 0xe4 0xb5 0xFF)
    , ("navajowhite", rgba 0xff 0xde 0xad 0xFF)
    , ("navy", rgba 0x00 0x00 0x80 0xFF)
    , ("oldlace", rgba 0xfd 0xf5 0xe6 0xFF)
    , ("olive", rgba 0x80 0x80 0x00 0xFF)
    , ("olivedrab", rgba 0x6b 0x8e 0x23 0xFF)
    , ("orange", rgba 0xff 0xa5 0x00 0xFF)
    , ("orangered", rgba 0xff 0x45 0x00 0xFF)
    , ("orchid", rgba 0xda 0x70 0xd6 0xFF)
    , ("palegoldenrod", rgba 0xee 0xe8 0xaa 0xFF)
    , ("palegreen", rgba 0x98 0xfb 0x98 0xFF)
    , ("paleturquoise", rgba 0xaf 0xee 0xee 0xFF)
    , ("palevioletred", rgba 0xdb 0x70 0x93 0xFF)
    , ("papayawhip", rgba 0xff 0xef 0xd5 0xFF)
    , ("peachpuff", rgba 0xff 0xda 0xb9 0xFF)
    , ("peru", rgba 0xcd 0x85 0x3f 0xFF)
    , ("pink", rgba 0xff 0xc0 0xcb 0xFF)
    , ("plum", rgba 0xdd 0xa0 0xdd 0xFF)
    , ("powderblue", rgba 0xb0 0xe0 0xe6 0xFF)
    , ("purple", rgba 0x80 0x00 0x80 0xFF)
    , ("rebeccapurple", rgba 0x66 0x33 0x99 0xFF)
    , ("red", rgba 0xff 0x00 0x00 0xFF)
    , ("rosybrown", rgba 0xbc 0x8f 0x8f 0xFF)
    , ("royalblue", rgba 0x41 0x69 0xe1 0xFF)
    , ("saddlebrown", rgba 0x8b 0x45 0x13 0xFF)
    , ("salmon", rgba 0xfa 0x80 0x72 0xFF)
    , ("sandybrown", rgba 0xf4 0xa4 0x60 0xFF)
    , ("seagreen", rgba 0x2e 0x8b 0x57 0xFF)
    , ("seashell", rgba 0xff 0xf5 0xee 0xFF)
    , ("sienna", rgba 0xa0 0x52 0x2d 0xFF)
    , ("silver", rgba 0xc0 0xc0 0xc0 0xFF)
    , ("skyblue", rgba 0x87 0xce 0xeb 0xFF)
    , ("slateblue", rgba 0x6a 0x5a 0xcd 0xFF)
    , ("slategray", rgba 0x70 0x80 0x90 0xFF)
    , ("slategrey", rgba 0x70 0x80 0x90 0xFF)
    , ("snow", rgba 0xff 0xfa 0xfa 0xFF)
    , ("springgreen", rgba 0x00 0xff 0x7f 0xFF)
    , ("steelblue", rgba 0x46 0x82 0xb4 0xFF)
    , ("tan", rgba 0xd2 0xb4 0x8c 0xFF)
    , ("teal", rgba 0x00 0x80 0x80 0xFF)
    , ("thistle", rgba 0xd8 0xbf 0xd8 0xFF)
    , ("tomato", rgba 0xff 0x63 0x47 0xFF)
    , ("turquoise", rgba 0x40 0xe0 0xd0 0xFF)
    , ("violet", rgba 0xee 0x82 0xee 0xFF)
    , ("wheat", rgba 0xf5 0xde 0xb3 0xFF)
    , ("white", rgba 0xff 0xff 0xff 0xFF)
    , ("whitesmoke", rgba 0xf5 0xf5 0xf5 0xFF)
    , ("yellow", rgba 0xff 0xff 0x00 0xFF)
    , ("yellowgreen", rgba 0x9a 0xcd 0x32 0xFF)
    ]
{-# NOINLINE namedColors #-}
