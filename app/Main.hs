{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as TL
import Network.HTTP.Types.URI (urlEncode)
import Network.Wai.Middleware.Static (addBase)
import Web.Scotty

import Data.Char (isSpace)

-- Data model

data Choice = Choice
  { choiceLabel :: T.Text
  , choiceNextId :: T.Text
  } deriving (Show)

data Node = Node
  { nodeId :: T.Text
  , nodeText :: T.Text
  , nodeArt :: T.Text
  , nodeChoices :: [Choice]
  } deriving (Show)

type Story = M.Map T.Text Node

main :: IO ()
main = do
  story <- loadStory "story.txt"
  scotty 3000 $ do
    middleware (addBase "static")

    get "/" $ renderNode story "start"
    get "/n/:id" $ do
      nodeIdParam <- param "id"
      renderNode story nodeIdParam

renderNode :: Story -> T.Text -> ActionM ()
renderNode story nodeIdParam =
  case M.lookup nodeIdParam story of
    Nothing -> html (pageHtml "Missing node" (missingHtml nodeIdParam))
    Just n -> html (pageHtml ("Node: " <> nodeId n) (nodeHtml n))

pageHtml :: T.Text -> TL.Text -> TL.Text
pageHtml title body =
  TL.concat
    [ "<!doctype html><html><head><meta charset=\"utf-8\">"
    , "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
    , "<title>", TL.fromStrict (escapeHtml title), "</title>"
    , "<style>", css, "</style>"
    , "</head><body>"
    , "<main class=\"wrap\">"
    , "<header class=\"title\"><h1>ASCII IF</h1></header>"
    , body
    , "</main></body></html>"
    ]

css :: TL.Text
css =
  TL.unlines
    [ ":root { --bg:#111; --card:#1a1a1a; --fg:#f2f2f2; --muted:#b5b5b5; --accent:#90d1ff; }"
    , "* { box-sizing:border-box; }"
    , "body { margin:0; font-family: 'IBM Plex Mono', ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; background:radial-gradient(1200px circle at 10% 10%, #1b1b1b 0%, #111 50%, #0b0b0b 100%); color:var(--fg); }"
    , ".wrap { max-width:900px; margin:0 auto; padding:48px 20px; }"
    , ".title h1 { margin:0 0 24px 0; font-weight:700; letter-spacing:2px; text-transform:uppercase; }"
    , ".card { background:var(--card); border:1px solid #2a2a2a; border-radius:12px; padding:24px; box-shadow:0 10px 40px rgba(0,0,0,0.4); }"
    , ".art { white-space:pre; font-size:14px; color:var(--muted); margin:0 0 16px 0; }"
    , ".text { font-size:18px; line-height:1.6; margin:0 0 16px 0; }"
    , ".choices { list-style:none; padding:0; margin:16px 0 0 0; }"
    , ".choices li { margin:8px 0; }"
    , ".choices a { color:var(--accent); text-decoration:none; border-bottom:1px dashed transparent; }"
    , ".choices a:hover { border-bottom-color:var(--accent); }"
    , ".missing { color:#ff9b9b; }"
    ]

nodeHtml :: Node -> TL.Text
nodeHtml n =
  TL.concat
    [ "<section class=\"card\">"
    , artBlock (nodeArt n)
    , textBlock (nodeText n)
    , choicesBlock (nodeChoices n)
    , "</section>"
    ]

missingHtml :: T.Text -> TL.Text
missingHtml nid =
  TL.concat
    [ "<section class=\"card\">"
    , "<p class=\"missing\">Missing node id: ", TL.fromStrict (escapeHtml nid), "</p>"
    , "<p><a href=\"/\">Back to start</a></p>"
    , "</section>"
    ]

artBlock :: T.Text -> TL.Text
artBlock artTxt
  | T.null artTxt = ""
  | otherwise = TL.concat ["<pre class=\"art\">", TL.fromStrict (escapeHtml artTxt), "</pre>"]

textBlock :: T.Text -> TL.Text
textBlock txt
  | T.null txt = ""
  | otherwise =
      let paras = splitParagraphs txt
      in TL.concat (map paraHtml paras)

paraHtml :: T.Text -> TL.Text
paraHtml t = TL.concat ["<p class=\"text\">", TL.fromStrict (escapeHtml t), "</p>"]

choicesBlock :: [Choice] -> TL.Text
choicesBlock cs
  | null cs = "<p class=\"text\"><em>The End.</em></p>"
  | otherwise =
      TL.concat
        [ "<ol class=\"choices\">"
        , TL.concat (map choiceHtml cs)
        , "</ol>"
        ]

choiceHtml :: Choice -> TL.Text
choiceHtml c =
  TL.concat
    [ "<li><a href=\"/n/"
    , TL.fromStrict (escapeUrl (choiceNextId c))
    , "\">"
    , TL.fromStrict (escapeHtml (choiceLabel c))
    , "</a></li>"
    ]

escapeHtml :: T.Text -> T.Text
escapeHtml = T.concatMap go
  where
    go '<' = "&lt;"
    go '>' = "&gt;"
    go '&' = "&amp;"
    go '"' = "&quot;"
    go '\'' = "&#39;"
    go c = T.singleton c

escapeUrl :: T.Text -> T.Text
escapeUrl = TE.decodeUtf8 . urlEncode True . TE.encodeUtf8

splitParagraphs :: T.Text -> [T.Text]
splitParagraphs txt =
  let ls = T.lines txt
      groups = foldr step [] ls
  in map (T.intercalate "\n") groups
  where
    step line []
      | T.all isSpace line = []
      | otherwise = [[line]]
    step line acc@(g:gs)
      | T.all isSpace line = [] : acc
      | otherwise = (line : g) : gs

-- Parsing

loadStory :: FilePath -> IO Story
loadStory path = do
  content <- BL.readFile path
  let text = TE.decodeUtf8 (BL.toStrict content)
      nodes = parseStory text
      story = M.fromList [(nodeId n, n) | n <- nodes]
  pure story

parseStory :: T.Text -> [Node]
parseStory input = go (T.lines input) Nothing []
  where
    go [] Nothing acc = reverse acc
    go [] (Just n) acc = reverse (finalizeNode n : acc)
    go (l:ls) cur acc
      | T.isPrefixOf "::" l =
          let cmd = T.strip (T.drop 2 l)
          in case () of
               _ | T.isPrefixOf "#" cmd -> go ls cur acc
                 | T.isPrefixOf "node" cmd ->
                     let newNode = startNode cmd
                         acc' = maybe acc (\n -> finalizeNode n : acc) cur
                     in go ls (Just newNode) acc'
                 | cmd == "text" ->
                     case cur of
                       Nothing -> error "text block before any node"
                       Just _ -> go ls (fmap (setMode "text") cur) acc
                 | cmd == "endtext" ->
                     case cur of
                       Nothing -> error "endtext before any node"
                       Just _ -> go ls (fmap (setMode "") cur) acc
                 | cmd == "art" ->
                     case cur of
                       Nothing -> error "art block before any node"
                       Just _ -> go ls (fmap (setMode "art") cur) acc
                 | cmd == "endart" ->
                     case cur of
                       Nothing -> error "endart before any node"
                       Just _ -> go ls (fmap (setMode "") cur) acc
                 | T.isPrefixOf "choice" cmd ->
                     case cur of
                       Nothing -> error "choice before any node"
                       Just _ -> go ls (fmap (addChoice cmd) cur) acc
                 | cmd == "endnode" ->
                     case cur of
                       Nothing -> error "endnode before any node"
                       Just n -> go ls Nothing (finalizeNode n : acc)
                 | otherwise -> error ("unknown directive: " <> T.unpack cmd)
      | otherwise =
          case cur of
            Nothing -> go ls cur acc
            Just n -> go ls (Just (appendLine l n)) acc

-- Node parsing helpers

data BuildNode = BuildNode
  { bId :: T.Text
  , bText :: [T.Text]
  , bArt :: [T.Text]
  , bChoices :: [Choice]
  , bMode :: T.Text
  }

startNode :: T.Text -> BuildNode
startNode cmd =
  let rest = T.strip (T.drop 4 cmd)
      ident =
        case T.stripPrefix "id=" rest of
          Just v -> T.strip v
          Nothing -> rest
  in BuildNode ident [] [] [] ""

setMode :: T.Text -> BuildNode -> BuildNode
setMode m n = n { bMode = m }

appendLine :: T.Text -> BuildNode -> BuildNode
appendLine line n
  | bMode n == "text" = n { bText = line : bText n }
  | bMode n == "art" = n { bArt = line : bArt n }
  | otherwise = n

addChoice :: T.Text -> BuildNode -> BuildNode
addChoice cmd n =
  let rest = T.strip (T.drop 6 cmd)
      (labelPart, targetPart) = T.breakOn "->" rest
      label = T.strip labelPart
      target = T.strip (T.drop 2 targetPart)
  in if T.null label || T.null target
       then n
       else n { bChoices = bChoices n ++ [Choice label target] }

finalizeNode :: BuildNode -> Node
finalizeNode n =
  Node
    { nodeId = bId n
    , nodeText = T.intercalate "\n" (reverse (bText n))
    , nodeArt = T.intercalate "\n" (reverse (bArt n))
    , nodeChoices = bChoices n
    }
