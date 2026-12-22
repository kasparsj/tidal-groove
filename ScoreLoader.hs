-- Passive score loading for GHCi. Grammar limited to artist paragraphs and
-- ordinary monomorphic data/value declarations.
module ScoreLoader (Loader, newLoader, openScoreG, publishAliasesG, checkedRowG, scoreScriptG) where

import Groove (paragraphsG)
import Control.Monad (unless, forM)
import Data.Char (isSpace, isAlpha, isAlphaNum, isLower, isUpper, isDigit, isSymbol, isPunctuation)
import Data.IORef
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Unique (newUnique, hashUnique)
import System.Directory (listDirectory)
import System.FilePath ((</>), takeExtension)
import Text.Read (readMaybe)

data Loader = Loader (IORef (S.Set String))
newLoader :: IO Loader
newLoader = Loader <$> newIORef S.empty
-- Publication primitives live inside this compiled module, never in the
-- artist's interactive namespace.
publishAliasesG :: Loader -> a -> [String] -> String -> IO String
publishAliasesG (Loader names) committed current script =
  committed `seq` (modifyIORef' names (S.union (S.fromList current)) >> pure script)

openScoreG :: Loader -> FilePath -> IO String
openScoreG (Loader names) dir = do
  files <- L.sortOn ordinal . filter numbered <$> listDirectory dir
  parent <- readFile (dir </> "performance.tidal")
  sheets <- forM files $ \file -> (,) file <$> readFile (dir </> file)
  previous <- readIORef names
  uid <- hashUnique <$> newUnique
  either fail return (scoreScriptG uid (S.toList previous) parent sheets)
  where ordinal = read . takeWhile isDigit :: String -> Int
        numbered name = takeExtension name == ".tidal" && not (null name) && isDigit (head name)

-- Preserve whitespace and string/character literals when namespacing.
data Tok = Ident String | Symbol String | Literal String | Space String | Comment String deriving (Eq,Show)
lexScore :: String -> [Tok]
lexScore [] = []
lexScore s@(c:cs)
  | isSpace c = let (x,xs) = span isSpace s in Space x:lexScore xs
  | lineComment s = let (x,xs) = break (=='\n') s in Comment x:lexScore xs
  | "{-" `L.isPrefixOf` s = let (x,xs) = block 1 "{-" (drop 2 s) in Comment x:lexScore xs
  | c=='"' = let (x,xs) = quoted c [c] cs in Literal x:lexScore xs
  | c=='\'' = case reads s :: [(Char,String)] of
      [(_,rest)] -> Literal (take (length s-length rest) s):lexScore rest
      _ -> Symbol [c]:lexScore cs
  | isAlpha c || c=='_' = let (x,xs) = span (\a -> isAlphaNum a || a=='_' || a=='\'') s in Ident x:lexScore xs
  | symbolChar c = let (x,xs) = span symbolChar s in Symbol x:lexScore xs
  | otherwise = Symbol [c]:lexScore cs
  where
    -- A dash sequence followed by an operator symbol is not a Haskell
    -- line comment (e.g. -->). Do not let it obscure staged declarations.
    lineComment text = "--" `L.isPrefixOf` text &&
      case dropWhile (=='-') text of
        x:_ -> not (symbolChar x)
        [] -> True
    symbolChar x = (isSymbol x || isPunctuation x) && x `notElem` ("(),;[]`{}'\"_" :: String)
    quoted _ acc [] = (reverse acc,[])
    quoted q acc ('\\':a:rest) = quoted q (a:'\\':acc) rest
    quoted q acc (a:rest) | a==q = (reverse (a:acc),rest)
                           | otherwise = quoted q (a:acc) rest
    block _ acc [] = (acc,[])
    block n acc rest
      | "{-" `L.isPrefixOf` rest = block (n+1) (acc++"{-") (drop 2 rest)
      | "-}" `L.isPrefixOf` rest = if n==1 then (acc++"-}",drop 2 rest) else block (n-1) (acc++"-}") (drop 2 rest)
      | otherwise = block n (acc++take 1 rest) (drop 1 rest)

tokText :: Tok -> String
tokText t = case t of
  Ident x -> x; Symbol x -> x; Literal x -> x; Space x -> x; Comment x -> x
codeTokens :: String -> [String]
codeTokens = map tokText . filter useful . lexScore
  where useful (Space _) = False; useful (Comment _) = False; useful _ = True

-- Qualified globals (A.Policy, P.at, etc.) are not candidate aliases.
renameCode :: M.Map String String -> String -> String
renameCode env = concat . go False . lexScore
  where
    go _ [] = []
    go _ (Ident x:Symbol ".":ts) | not (null x) && isUpper (head x) = x:".":go True ts
    go qualified (Ident x:ts) = (if qualified then x else M.findWithDefault x x env):go False ts
    go _ (t:ts) = tokText t:go False ts

isValue, isType :: String -> Bool
isValue xs = not (null xs) && (isLower (head xs) || head xs=='_') && validIdent xs && xs `notElem` keywords
keywords :: [String]
keywords = words "_ case class data default deriving do else foreign if import in infix infixl infixr instance let module newtype of then type where as qualified hiding forall mdo family role pattern stock anyclass via group by using proc rec safe unsafe interruptible export label dynamic static unit signature dependency"
isType xs = not (null xs) && isUpper (head xs) && validIdent xs
validIdent xs = all (\x -> isAlphaNum x || x=='_' || x=='\'') xs

data Alias = Value String | Type String | Constructor String Int | Record String [String] deriving (Eq,Ord,Show)
aliasName :: Alias -> String
aliasName (Value x) = x
aliasName (Type x) = x
aliasName (Constructor x _) = x
aliasName (Record x _) = x

declarations :: [[String]] -> Either String ([String],[Alias])
declarations blocks = do
  let candidates = [b | b@(first:_) <- blocks, any (`L.isPrefixOf` first) ["let ","data ","newtype ","type "]]
  unless (all (\b -> not ('\t' `elem` unlines b) && not ("{-#" `L.isInfixOf` unlines b)) candidates)
    (Left "Use space indentation and no pragmas in score declarations")
  unless (all (notElem ";" . codeTokens . unlines) candidates)
    (Left "Semicolons are not supported in score declarations")
  parsed <- mapM parse candidates
  let aliases = L.nub (concatMap snd parsed)
  unless (and [length [a | a <- aliases, sameKind a b, aliasName a == aliasName b] == 1 | b <- aliases])
    (Left "Conflicting score declarations")
  return (concatMap fst parsed,aliases)
  where
    sameKind (Value _) (Value _) = True
    sameKind (Type _) (Type _) = True
    sameKind (Constructor _ _) (Constructor _ _) = True
    sameKind (Record _ _) (Record _ _) = True
    sameKind _ _ = False
    parse b@(first:rest)
      | Just line <- L.stripPrefix "let " first = do
          unless (all (\l -> all isSpace l || "    " `L.isPrefixOf` l || "--" `L.isPrefixOf` l) rest)
            (Left "Indent declaration continuations under let")
          let normalized = line:map (\l -> maybe l id (L.stripPrefix "    " l)) rest
              text = unlines normalized
          ns <- mapM namedBinding (topLevelBindings text)
          return (normalized,ns)
      | otherwise = do
          unless (all (\l -> null l || isSpace (head l) || "--" `L.isPrefixOf` l) rest)
            (Left "Indent data/type declaration continuations")
          tokens <- one "Expected exactly one data/type declaration per paragraph" (topLevelBindings (unlines b))
          aliases <- parseData tokens
          return (b,aliases)
    parse [] = Left "Empty declaration"

-- Discover declarations from the same lexical stream as rewriting.
-- Comments and multiline literals must not create spurious binding starts.
topLevelBindings :: String -> [[String]]
topLevelBindings = collect 0 [] . lexScore
  where
    collect _ acc [] = [reverse acc | not (null acc)]
    collect col acc (tok:rest) =
      let raw = tokText tok
          next = foldl (\n c -> if c=='\n' then 0 else n+1) col raw
      in case tok of
        Space _ -> collect next acc rest
        Comment _ -> collect next acc rest
        _ | col==0 && not (null acc) -> reverse acc:collect next [raw] rest
          | otherwise -> collect next (raw:acc) rest

-- Only prefix equations with one public name (or its single type signature)
-- are supported. Grouped/list argument patterns are local to the function,
-- but an as-pattern or infix equation at the outer LHS may bind other names.
namedBinding :: [String] -> Either String Alias
namedBinding (name:rest) | isValue name = do
  (lhs,delimiter) <- splitLhs [] [] rest
  unless (delimiter=="=" || delimiter=="::" && null lhs)
    (Left "Expected one named binding or a single-name type signature")
  unless (validArgs lhs)
    (Left "Expected a prefix function equation with simple arguments")
  return (Value name)
  where
    splitLhs _ _ [] = Left "Expected a named equation or type signature"
    splitLhs stack acc (x:xs)
      | null stack && x `elem` ["=","::"] = Right (reverse acc,x)
      | x `elem` ["(","[","{"] = splitLhs (matching x:stack) (x:acc) xs
      | x `elem` [")","]","}"] = case stack of
          top:others | x==top -> splitLhs others (x:acc) xs
          _ -> Left "Unbalanced function argument pattern"
      | otherwise = splitLhs stack (x:acc) xs
    matching "(" = ")"
    matching "[" = "]"
    matching _ = "}"
    validArgs = args 0
    args depth [] = depth==0
    args depth (x:xs)
      | x `elem` ["@","`"] = False
      | x `elem` ["(","["] = args (depth+1) xs
      | x `elem` [")","]"] = depth>0 && args (depth-1) xs
      | depth>0 = args depth xs
      | x=="_" || isValue x || isType x || all isDigit x ||
          (not (null x) && head x `elem` ['"','\'']) = args depth xs
      | otherwise = False
namedBinding _ = Left "Expected a simple named value declaration"

parseData :: [String] -> Either String [Alias]
parseData (kind:name:"=":body)
  | kind=="type" && isType name = Right [Type name]
  | kind `elem` ["data","newtype"] && isType name = do
      let constructors = splitTop "|" (takeWhile (/="deriving") body)
      cs <- concat <$> mapM parseConstructor constructors
      return (Type name:cs)
parseData _ = Left "Expected a monomorphic named data/newtype/type declaration"

splitTop :: String -> [String] -> [[String]]
splitTop delim = go 0 []
  where
    go _ acc [] = [reverse acc]
    go depth acc (t:ts)
      | t==delim && depth==0 = reverse acc:go depth [] ts
      | otherwise = go (adjust depth t) (t:acc) ts
    adjust d t | t `elem` ["(","[","{"] = d+1
               | t `elem` [")","]","}"] = d-1
               | otherwise = d

parseConstructor :: [String] -> Either String [Alias]
parseConstructor (name:"{":fields)
  | isType name, not (null fields), last fields=="}" = do
      names <- fieldNames (splitTop "," (init fields))
      return [Record name names]
  where
    fieldNames [] = Right []
    fieldNames pieces = collect [] pieces
    collect _ [] = Left "Incomplete record field declaration"
    collect pending (piece:rest) = case break (=="::") piece of
      ([n],[]) | isValue n -> collect (pending++[n]) rest
      ([n],"::":ty) | isValue n, not (null ty) ->
        ((pending++[n])++) <$> fieldNames rest
      _ -> Left "Expected named record fields"
parseConstructor (name:args) | isType name = do
  argc <- countArgs args
  return [Constructor name argc]
  where
    countArgs [] = Right 0
    countArgs (t:ts)
      | t=="(" || t=="[" = do
          remArgs <- close 1 ts
          (1+) <$> countArgs remArgs
      | isType t || isValue t = (1+) <$> countArgs ts
      | otherwise = Left "Constructor arguments must be simple types or parenthesized type expressions"
    close _ [] = Left "Unclosed constructor argument"
    close depth (t:ts)
      | t `elem` ["(","["] = close (depth+1) ts
      | t `elem` [")","]"] = if depth==1 then Right ts else close (depth-1) ts
      | otherwise = close depth ts
parseConstructor _ = Left "Expected a named data constructor"

data MovementSource = MovementSource
  { handleName :: String, movementName :: String, yCoord :: Int, width :: Int
  , rowLabel :: String, rowParser :: String, rawPatterns :: String
  , rows :: [(String,String)], voices :: [(Int,String)]
  } deriving Show

paragraphs :: String -> [[String]]
paragraphs = filter (not . null) . map (dropWhile (\s -> "--" `L.isPrefixOf` dropWhile isSpace s)) . paragraphsG . lines

startsWith :: String -> String -> Bool
startsWith token = (==[token]) . take 1 . codeTokens

one :: String -> [a] -> Either String a
one _ [x] = Right x
one reason _ = Left reason

readHeader :: Read a => String -> String -> Either String (a,String)
readHeader kind source = case reads source of
  [(x,rest)] -> Right (x,rest)
  _ -> Left ("Invalid "++kind++" header: "++source)

child :: String -> [String] -> Either String (Either (String,String) (Int,String))
child expected (prefix:expression) = do
  let (scope,rest) = break (=='$') prefix
  unless (words scope==["inMovement",expected] && not (null rest)) (Left ("Wrong movement scope: "++prefix++" (expected "++expected++")"))
  let body = dropWhile isSpace (unlines (drop 1 rest:expression))
  case L.stripPrefix "section " body of
    Just expr -> Left <$> readHeader "child section" expr
    Nothing -> case L.stripPrefix "instrument " body of
      Just expr -> Right <$> readHeader "child instrument" expr
      Nothing -> Left "An inMovement paragraph must contain one section or instrument"
child _ _ = Left "Missing child paragraph"

loadMovement :: (FilePath,String) -> Either String MovementSource
loadMovement (path,source) = do
  let blocks = paragraphs source
  movement <- one ("Expected one movement declaration in "++path)
    [rest | [line] <- blocks, Just rest <- [L.stripPrefix "movement " line]]
  unless (length [() | hd:_ <- blocks, startsWith "movement" hd]==1)
    (Left "Malformed or duplicate movement declaration")
  (handle,rest) <- readHeader "movement handle" movement
  (name,args) <- readHeader "movement name" rest
  unless (isValue handle && not (null name)) (Left "Invalid movement identity")
  (y,w,label,parser,raw) <- case words args of
    [a,b,c,d,e] | Just v <- readMaybe a, Just n <- readMaybe b, n>0, v>=0, v<=127,
                  all isValue [c,d,e] -> Right (v,n,c,d,e)
    _ -> Left "Expected Y coordinate, positive width, label, row parser and raw patterns"
  -- Never drop a section silently when a scope word is misspelled.
  let childCommand line = case codeTokens line of
        [] -> False
        ts@(first:_) -> isChild first || any isChild [cmd | ("$",cmd) <- zip ts (tail ts)]
      isChild cmd = cmd == "section" || cmd == "instrument"
      unscoped = [hd | b@(hd:_) <- blocks, not (startsWith "inMovement" hd),
                       not (any (`startsWith` hd) ["let","data","type","newtype"]), any childCommand b]
  unless (null unscoped) (Left "Start each child paragraph with inMovement and its movement handle")
  children <- mapM (child handle) [b | b@(hd:_) <- blocks, startsWith "inMovement" hd]
  let sections = [x | Left x <- children]
      instruments = [x | Right x <- children]
      names = map fst sections
  unless (not (null sections) && all (not . null) names && L.nub names==names)
    (Left "Expected distinct nonempty child sections")
  unless (not (null instruments) && map fst instruments==[1..length instruments] &&
          children==map Left sections++map Right instruments)
    (Left "Write all sections before instruments numbered consecutively from one")
  unless (all (not . null . codeTokens . snd) sections && all (not . null . codeTokens . snd) instruments)
    (Left "Missing section or instrument expression")
  return (MovementSource handle name y w label parser raw sections instruments)

-- The parent may freely edit numeric expressions but must name the authored
-- movement once, as the final argument to one of the placement constructors.
placement :: [String] -> MovementSource -> Int -> (String,String) -> Either String (String,String)
placement handles movement idx (name,expr) = do
  unless (name==movementName movement) (Left "Expected exact ordered parent movement coverage")
  case codeTokens expr of
    "(":fn:args | fn `elem` ["at","stagger","only"], length args>=2, last args==")",
                  args !! (length args-2)==handleName movement,
                  null (L.intersect handles (take (length args-2) args)) ->
      let lastArgument = length (codeTokens expr)-2
          meaningful t = case t of { Space _ -> False; Comment _ -> False; _ -> True }
          rewrite _ [] = []
          rewrite n (t:ts)
            | not (meaningful t) = tokText t:rewrite n ts
            | n==1 = ("P."++fn):rewrite (n+1) ts
            | n==lastArgument = show idx:rewrite (n+1) ts
            | otherwise = tokText t:rewrite (n+1) ts
      in Right (name,concat (rewrite 0 (lexScore expr)))
    _ -> Left ("Invalid placement or reference for "++name)

-- A section must be addressable by its written name on later live edits.
checkedRowG :: (row -> String) -> (String -> [cell] -> Either String row) -> String -> [cell] -> Either String row
checkedRowG label parse name cells = do
  row <- parse name cells
  unless (label row == name) (Left ("Row parser changed section name: " ++ name))
  return row

scoreScriptG :: Int -> [String] -> String -> [(FilePath,String)] -> Either String String
scoreScriptG attempt stale parentSource files = do
  moves <- mapM loadMovement files
  let handles = map handleName moves
      names = map movementName moves
      ordinals = map (readMaybe . takeWhile isDigit . fst :: (FilePath,String) -> Maybe Int) files
  unless (not (null moves) && length moves==length (L.nub handles) &&
          length moves==length (L.nub names) && length files==length (L.nub ordinals) && all (/=Nothing) ordinals)
    (Left "Expected distinct numbered movement declarations")
  unless (all ((==length (voices (head moves))) . length . voices) moves)
    (Left "All movements must declare the same number of instruments")
  let parent = paragraphs parentSource
      other = concatMap (paragraphs . snd) files
  unless (not (any (\b -> any (`startsWith` head b) ["inMovement","instrument"]) parent))
    (Left "The parent must use bare section placement paragraphs")
  policy <- one "Expected one compositionPolicy declaration"
    [unlines (rest:body) | hd:body <- parent, Just rest <- [L.stripPrefix "compositionPolicy " hd]]
  unless (length [() | hd:_ <- parent, startsWith "compositionPolicy" hd]==1) (Left "Malformed or duplicate compositionPolicy")
  parentSections <- mapM (readHeader "parent section" . unlines)
    [rest:body | hd:body <- parent, Just rest <- [L.stripPrefix "section " hd]]
  unless (map fst parentSections==names && length [() | hd:_ <- parent, startsWith "section" hd]==length names)
    (Left "Expected all parent sections in numbered movement order")
  placements <- sequence (zipWith3 (placement handles) moves [0..] parentSections)
  (decls,aliases) <- declarations (parent++other)
  let selectors = concat [fields | Record _ fields <- aliases]
  unless (length selectors == length (L.nub selectors))
    (Left "Use distinct field names for each record constructor")
  let declared = map aliasName aliases ++ selectors
      reserved = concatMap words
        [ "tidal grooveRuntime scoreLoader openScore within inMovement section instrument movement"
        , "compositionPolicy at stagger only hush once asap first list p mute unmute solo unsolo all"
        , "resetCycles setcps setI setF setS setB setR seekCycle loopSection returnToScore"
        , "restoreWritten showAnchorsG gf gi padG resetG morphG sweepG alignG spinG accentsG improvG"
        , "positionG readGState viewG startControlBridgeG pure seq return id map either error"
        , "undefined fail show read Prelude Runtime Loader Groove Phrase Pattern ControlPattern"
        , "VoicePolicy State Time P A True False Just Nothing Left Right IO Maybe Either String"
        , "Double Int Integer Bool Char Ordering LT EQ GT Note Arc Event bootWorkspace loadScript"
        , "bootConfig bootCapture oscmap openframeworks nudgeAll xfade xfadeIn histpan wait waitT"
        , "jump jumpIn jumpIn' jumpMod mortal interpolate interpolateIn clutch clutchIn anticipate"
        , "anticipateIn forId s sound silence fast slow orbit cps streamReplace streamSetCPS"
        , "gain n note pan speed rev stack every slowcat fastcat cat sometimes rarely often always"
        , "streamResetCycles lane defaultPolicyG plainFinishG firstFollowG varyG"
        ] ++ ["d"++show i | i <- [1..16 :: Int]]
      generated x = any (`L.isPrefixOf` x) ["scoreCandidate","ScoreCandidate","checkedscoreCandidate","CheckedScoreCandidate","scoreStaleCandidate","ScoreStaleCandidate"]
      protected x = x `elem` reserved || generated x
      rowReferences = concatMap (\m -> [rowLabel m,rowParser m,rawPatterns m]) moves
      staleNames = S.fromList (stale++handles) S.\\ S.fromList declared
      allCode = unlines (rowReferences++decls++[policy]++map snd placements ++ concatMap (map snd . rows) moves ++ concatMap (map snd . voices) moves)
      tokens = S.fromList (codeTokens allCode)
  unless (not (S.member ";" tokens)) (Left "Semicolons are not supported in staged score expressions")
  unless (not (any generated (S.toList tokens))) (Left "An authored score may not refer to an internal candidate namespace")
  unless (all (not . protected) (declared++handles)) (Left "Score declarations may not shadow runtime, native tracks or transport vocabulary")
  unless (all (`elem` declared) rowReferences) (Left "Every movement must declare its label, row parser and raw-pattern function in its own score")
  unless (null (L.intersect declared handles))
    (Left "Movement handles must not collide with declaration names")
  let prefix = "scoreCandidate"++show (abs attempt)++"_"
      fresh x = prefix++x
      stageName x = (if isType x then "ScoreCandidate"++show (abs attempt)++"_Type_" else prefix++"value_")++x
      -- Rename stale aliases to a distinct unbound namespace, including local
      -- binders. Lexical scopes still work (e.g. a previous "clap" selector
      -- reused as a parameter), but a free occurrence cannot see an old alias.
      staleName x = (if isType x then "ScoreStaleCandidate" else "scoreStaleCandidate")++show (abs attempt)++"_"++x
      env = M.fromList ([(x,stageName x) | x <- declared] ++ [(x,staleName x) | x <- S.toList staleNames])
      rename = renameCode env
      rowRef i j = fresh ("row"++show i++"_"++show j)
      voiceRef i j = fresh ("voice"++show i++"_"++show j)
      bind name expr = name++" = "++ indent expr
      indent expr = L.intercalate "\n    " (lines expr)
      list = ("["++) . (++"]") . L.intercalate ","
      makeMove i m =
        [bind (rowRef i j) (rename ("Loader.checkedRowG "++rowLabel m++" "++rowParser m++" "++show name++" "++expr)) | (j,(name,expr)) <- zip [1..] (rows m)]
        ++ [bind (voiceRef i j) (rename ("Prelude.id "++expr)) | (j,expr) <- voices m]
        ++ [fresh ("movement"++show i) ++ " = P.Movement "++show (movementName m)++" "++show (yCoord m)++
            " (P.ScoreSpec "++unwords (map (rename . ($ m)) [rowLabel,rowParser,rawPatterns])++")"++
             " (Groove.Phrase "++show (width m)++" (Prelude.map (Prelude.either Prelude.error Prelude.id) "++list [rowRef i j | j <- [1..length (rows m)]]++")) "++
            list [voiceRef i j | (j,_) <- voices m]]
      aliasCode name a = case a of
        Value x -> name x++" = "++stageName x
        Type x -> "type "++name x++" = "++stageName x
        -- Generate real selectors so the same record syntax works both
        -- in the staged sheet and when a paragraph is evaluated live.
        Record x fields -> "pattern "++name x++" {"++L.intercalate "," args++"} = "++unwords (stageName x:args)
          where args = map name fields
        Constructor x argc -> "pattern "++unwords (name x:args)++" = "++unwords (stageName x:args)
          where args = ["field"++show j | j <- [1..argc]]
      aliasesFor f = map (aliasCode f) aliases
      preflightAlias x = (if isType x then "Checked" else "checked")++stageName x
      block ls = unlines ([":{"]++ls++[":}"])
      moveList = list [fresh ("movement"++show i) | i <- [0..length moves-1]]
      placeList = list ["("++show n++", "++rename expr++")" | (n,expr) <- placements]
      staged = map rename decls ++ concat (zipWith makeMove [0..] moves)
        ++ [fresh "movements"++" = "++moveList,bind (fresh "placements") placeList,
            bind (fresh "activate") ("Runtime.activate grooveRuntime "++fresh "token"++" "++fresh "movements"++" "++fresh "placements"++" "++rename policy)]
        ++ aliasesFor preflightAlias
      commitAliasBlock = block (aliasesFor id ++ [h++" = Runtime.handle "++fresh "committed"++" "++show i | (i,h) <- zip [0..] handles])
  return (unlines [fresh "token"++" <- Runtime.beginCandidate grooveRuntime",block staged,
    fresh "committed"++" <- "++fresh "activate",
    ":cmd Loader.publishAliasesG scoreLoader "++fresh "committed"++" "++show (declared++handles)++" "++show commitAliasBlock])
