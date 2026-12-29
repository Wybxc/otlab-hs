{-# LANGUAGE CPP #-}
module Gallery (writeGallery) where

import Data.Bits ((.&.), shiftR, shiftL)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.List (intercalate)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.IO as T
import OTLab
import OTLab.Pipeline
import Programs (Example(..))
#ifdef PACKAGE_DATA
import Paths_otlab_hs (getDataFileName)
#endif

-- Keep the page usable offline even when the browser blocks sibling files.
base64 :: B.ByteString -> String
base64 = encode . map fromIntegral . B.unpack
  where
    alphabet = C.pack "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"
    letter i = C.index alphabet (i .&. 63)
    triple a b c =
      [letter (shiftR a 2),letter (shiftL a 4 + shiftR b 4),
       letter (shiftL b 2 + shiftR c 6),letter c]
    encode (a:b:c:rest) = triple a b c ++ encode rest
    encode [a,b] = take 3 (triple a b 0) ++ "="
    encode [a] = take 2 (triple a 0 0) ++ "=="
    encode [] = []

escape :: String -> String
escape = concatMap $ \c -> case c of
  '&' -> "&amp;"
  '<' -> "&lt;"
  '>' -> "&gt;"
  '"' -> "&quot;"
  _ -> [c]

describe :: String -> (String,String,String)
describe key = case key of
  "digit7" -> ("逐位取模","每一位都是 0 到 9 内的整数。编译器可以逐个求值，把结果直接画进输入字形。","rs <- mapE (liftHost (\\x -> x `mod` 7)) ds")
  "table7" -> ("检查有限表","把十个输入和对应结果存成一张表。若有任何可能出现的输入缺行，编译就会失败。","let cert = certifyOn [0..9] (`mod` 7)\nrs <- mapE (tableE cert) ds")
  "number7" -> ("整串取模","输入可以任意长。符号表达式保留取模操作，优化器据此让扫描只记住余数。","n <- decimal ds\nr <- mapE (\\x -> x `E.mod` 7) n")
  "decimal" -> ("整除判断","保留原数字，依次显示能否被 6 和 3 整除。两个判断共用同一份十进制输入。","checks [6,3]")
  "preview" -> ("三步扫描","先算前缀异或，再与下一位异或，最后再算一次前缀异或。试试长度只有一位的输入。","preview")
  "cascade" -> ("五层累加","每一层都累加上一层的输出并取模。查看底部的计划，看看五层计算如何切成几趟查找。","cascade [3,2,2,2,2]")
  "huge7" -> ("阈值与余数","数字至少为 12345678 且能被 7 整除时打勾。可以在最前面加几个零。","threshold 12345678")
  "quoted" -> ("引号外的数字","只拼接引号外的数字，再判断能否被 7 整除。参与运算的位置会被标亮。","quoted")
  "maxmark" -> ("最大值回传","向右找出最大值，向左广播结果。所有并列的最大值都会被标亮。","maxmark")
  "sharedShift" -> ("共享移位","展示向右移动三位的结果，用移动八位的比特标亮，再附上后者的 1 的数量模 10。","sharedShift")
  "plot" -> ("数字绘图","点的高度按整串最大值归一化。键入更大的数字，观察前面的点如何一起移动。","plot")
  "stack" -> ("标记堆叠","A 开始新的一列，B 叠到上一枚点的锚点上。试试把连续的 B 换成 A。","stack")
  "connect" -> ("游标连接","每个 0 抬高后续位置，每个 1 降低后续位置。末尾保留原有宽度。","connect")
  "once" -> ("非递归替换","优先把 AA 合成 A，剩下的单个 A 输出 10。新产生的 A 不再参与替换。","rewrite [(\"AA\",\"A\"),(\"A\",\"10\")] as")
  "z80Span" -> ("指令片段","识别 3E 加两个十六进制字符以及 76。参数直接复制到输出，末尾不完整的指令保持原样。","z80")
  "sum10" -> ("相邻和的前缀","先把每位和右邻相加，再对结果求前缀和，每步取个位数。","rightSum 10")
  "rule90" -> ("元胞自动机","每一代取左右邻居的异或，边界外补零。字体直接显示三代后的状态。","rule90 3")
  _ -> (key,"",key)

panel :: Int -> Example -> Compilation -> String
panel i e job =
  let key = name e
      (title,desc,snippet) = describe key
      c = selected job
      ir = lookupIR c
      p = path c
      tags = intercalate " → " (map encoding (lookups ir))
      size = show (B.length (fontBytes c))
      field k v = " data-" ++ k ++ "=\"" ++ escape v ++ "\""
   in concat
     [ "<section",field "key" key,field "name" title,field "id" (show i)
     , field "alphabet" (M.keys (cmap ir)),field "sample" (sample e),field "size" size
     , field "passes" (show (passes p)),field "glyphs" (show (M.size (metrics ir)))
     , field "encoding" (if null tags then "cmap + hmtx" else tags)
     , field "font" (base64 (fontBytes c)),">"
     , "<p>",escape desc,"</p><pre>",escape snippet,"</pre><pre>"
     , escape (explain job),"</pre></section>\n" ]

writeGallery :: FilePath -> [(Example,Compilation)] -> IO ()
writeGallery file entries = do
#ifdef PACKAGE_DATA
  template <- getDataFileName "app/Preview.html" >>= T.readFile
#else
  template <- T.readFile "app/Preview.html"
#endif
  let panels = concat [panel i e job | (i,(e,job)) <- zip [1..] entries]
  T.writeFile file (T.replace (T.pack "<!-- PROGRAMS -->") (T.pack panels) template)
