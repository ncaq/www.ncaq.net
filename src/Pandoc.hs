module Pandoc (pandocCompilerCustom, tocField) where

import Data.Text qualified as T
import Hakyll
import Himari hiding (Context)
import Network.URI (escapeURIString, isUnescapedInURIComponent)
import Text.Pandoc
import Text.Pandoc.Transforms (eastAsianLineBreakFilter)
import Text.Pandoc.Writers.Shared (toTableOfContents)

-- | Pandocの設定。
-- 本文のHTMLを返すのに加えて、
-- 目次のHTMLを`tocSnapshot`のスナップショットに保存する。
pandocCompilerCustom :: Compiler (Item String)
pandocCompilerCustom =
  let extensions =
        -- 大したこと無いように見えて結構パフォーマンスに影響するので無効化する。
        disableExtension Ext_pandoc_title_block
          -- 記号を変に変えられるのは困るので無効化する。
          . disableExtension Ext_smart
          -- 一応自動見出し向けのidを入れる。
          . enableExtension Ext_auto_identifiers
          $ readerExtensions defaultHakyllReaderOptions
      -- pygmentizeでシンタックスハイライト。
      transformBlock (CodeBlock (_identifier, classes, _keyValue) str) =
        let fileName = T.unwords classes
         in RawBlock (Format "html") . convert
              <$> unixFilter
                "uv"
                ( ["run", "pygmentize", "-f", "html"]
                    <> if T.null fileName then [] else ["-l", convert fileName]
                )
                (convert str)
      transformBlock x = pure x
      readerOptions =
        defaultHakyllReaderOptions
          { readerExtensions = extensions
          }
      writerOptions =
        setMathML . disableHighlight $
          defaultHakyllWriterOptions
            { writerSectionDivs = True -- HTML sectionの方を使う。
            , writerExtensions = extensions
            }
   in do
        document <-
          getResourceBody
            >>= readPandocWith readerOptions
            -- 東アジアの文字列に余計な空白が入らないようにする。
            -- 何故かコマンドラインオプションでは有効にならない。
            >>= traverse (bottomUpM transformBlock . eastAsianLineBreakFilter)
        -- 目次は本文とは別のスナップショットに保存する。
        -- 本文に埋め込むと記事の冒頭を切り取る概要やフィードに目次の文字列が混入してしまうため。
        _ <-
          saveSnapshot tocSnapshot $
            writePandocWith writerOptions (tableOfContents writerOptions <$> document)
        pure $ writePandocWith writerOptions document

-- | 目次のHTMLを保存するスナップショットの名前。
tocSnapshot :: Snapshot
tocSnapshot = "toc"

-- | 目次を出すのに必要な見出しの数。
-- 見出しが1つ以下の記事では目次があっても辿る先がほとんど無く邪魔なだけなので出さない。
tocMinimumHeadings :: Int
tocMinimumHeadings = 2

-- | 記事の見出しから目次だけを持つ文書を作る。
-- 見出しが`tocMinimumHeadings`に満たない場合は空の文書を返す。
-- リンク先のidは`Ext_auto_identifiers`によってreaderが見出しに振ったものなので、
-- 本文の`section`のidと必ず対応する。
tableOfContents :: WriterOptions -> Pandoc -> Pandoc
tableOfContents writerOptions (Pandoc _ blocks) =
  let toc = bottomUp escapeFragment $ toTableOfContents writerOptions blocks
   in Pandoc nullMeta [toc | tocMinimumHeadings <= countTocItems toc]

-- | 目次のリンクのフラグメントをパーセントエンコードする。
-- 日本語の見出しのidをそのまま`href`に書くとURIとして不正になり、
-- tidyの検証を通らないため。
-- webブラウザはフラグメントをデコードしてからidと照合するので、
-- `section`のidは日本語のままで対応が取れる。
escapeFragment :: Inline -> Inline
escapeFragment (Link attr inlines (T.stripPrefix "#" -> Just fragment, title)) =
  Link
    attr
    inlines
    ("#" <> convert (escapeURIString isUnescapedInURIComponent (convert fragment)), title)
escapeFragment x = x

-- | 目次に載る見出しの数を入れ子の中まで数える。
countTocItems :: Block -> Int
countTocItems (BulletList items) = sum $ (\item -> 1 + sum (countTocItems <$> item)) <$> items
countTocItems _ = 0

-- | 目次のHTMLを提供するフィールド。
-- 目次が空の記事ではフィールドごと存在しないことにして、
-- テンプレートの`$if(toc)$`で囲みごと省略できるようにする。
tocField :: Context a
tocField = field "toc" $ \item -> do
  toc <- loadSnapshotBody (itemIdentifier item) tocSnapshot
  if null toc
    then noResult "目次に載せるだけの見出しが存在しない"
    else pure toc

-- nixpkgsとHackageの最新でpandocのバージョンが異なるため、
-- WriterOptionsのフィールド名の変更をCPPで吸収する。

-- | 数式をMathMLで出力する。
setMathML :: WriterOptions -> WriterOptions
#if MIN_VERSION_pandoc(3, 11, 0)
setMathML opts = opts{writerMathMethod = MathML}
#else
setMathML opts = opts{writerHTMLMathMethod = MathML}
#endif

-- | Pygmentを使うのでPandocのハイライトは無効化する。
disableHighlight :: WriterOptions -> WriterOptions
#if MIN_VERSION_pandoc(3, 8, 0)
disableHighlight opts = opts{writerHighlightMethod = NoHighlighting}
#else
disableHighlight opts = opts{writerHighlightStyle = Nothing}
#endif
