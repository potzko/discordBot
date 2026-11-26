{-|
Module      : Bot.ImageDetector
Description : Image-pipeline action. Triggers on any line in the message
              whose first whitespace token is literally @img@ (case-
              insensitive); everything after that token on the same line
              is the pipeline text. The rest of the message is treated as
              chat and ignored.

              Pipeline text falls into two buckets:

                * **meta-commands** — manage the named-pipeline registry
                  and a few standalone replies:
                    img define <name> = <pipeline>
                    img undefine <name>
                    img list
                    img show <name>
                    img profile @user

                * **pipelines** — a '|'-separated op chain, where each
                  segment is either a primitive op or a user-defined name
                  that gets expanded inline before primitive dispatch:
                    img flip | invert
                    img my_compound | grayscale

              The image source resolves via the chain in
              'Bot.Image.SourceResolver': attached → reply chain → channel
              cache (lazily seeded from history).
-}

{-# LANGUAGE OverloadedStrings #-}
module Bot.ImageDetector (imageDetectorAction) where

import Discord.Types
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import qualified Data.Text as T
import Data.Char (isAlphaNum)
import Data.Maybe (listToMaybe)

import Bot.Util (sendMessageSafe)
import Bot.Types

import Bot.Image.Types (Job(..), JobSource(..))
import Bot.Image.Ops (knownOpNames, OpDoc(..), primitiveDocs)
import Bot.Image.Pipeline (resolvePipelineText)
import Bot.Image.Worker (ImageWorker, submitJob)
import Bot.Image.SavedPipelines
  ( SavedPipelines
  , PipelineOrigin(..)
  , definePipeline
  , undefinePipeline
  , lookupPipelineOrigin
  , listPipelines
  , clearUserPipelines
  , expandPipelineText
  )

-- | Reserved tokens that can't be used as user-pipeline names. Includes
--   the meta-command keywords (so @img list@ stays unambiguous) and every
--   primitive op (so a user-defined @flip@ can't shadow the built-in).
reservedNames :: [T.Text]
reservedNames = metaKeywords <> knownOpNames

-- | Right-pad text with spaces to a fixed column width. Used to align the
--   syntax / blurb columns in @img help@ output.
padTo :: Int -> T.Text -> T.Text
padTo n t = t <> T.replicate (max 0 (n - T.length t)) " "

-- | First message of @img help@ output: primitives + meta-commands.
--   Fixed-size — won't grow with the user's pipeline library.
helpPrimitivesAndMeta :: [OpDoc] -> T.Text
helpPrimitivesAndMeta docs =
  let width = max 32 (maximum (map (T.length . opDocSyntax) docs)) + 2
      fmtRow od = padTo width (opDocSyntax od) <> opDocBlurb od
      ls =
        [ "**image pipeline help**"
        , ""
        , "Run a pipeline: `img <pipeline>`  (e.g. `img flip | invert`)"
        , "Source: attachment -> reply chain -> channel history (1000-entry cache)"
        , "Caps: 2s + 2GB per step, 30s overall, queue holds 8 (10GB process heap)"
        , ""
        , "**primitives** (left-to-right; terminal ops end the chain)"
        , "```"
        ] ++ map fmtRow docs ++
        [ "```"
        , ""
        , "**meta-commands**"
        , "```"
        , "img define <name> = <pipeline>    define a reusable pipeline (snapshot)"
        , "img undefine <name>               remove a user-defined pipeline"
        , "img list                          list defined names (presets + user)"
        , "img show <name>                   show what a name expands to"
        , "img clean                         wipe all user-defined pipelines"
        , "img profile @user [| <pipeline>] upload the user's avatar, optionally piped through ops"
        , "img help                          this help"
        , "```"
        ]
  in T.intercalate "\n" ls

-- | Second message of @img help@: the bot's preset library and the
--   user's runtime additions, grouped. The same formatter is reused for
--   @img list@ output.
helpDefined :: [(T.Text, T.Text, PipelineOrigin)] -> T.Text
helpDefined pipes =
  let userRows   = [(n, b) | (n, b, UserPipeline)   <- pipes]
      presetRows = [(n, b) | (n, b, PresetPipeline) <- pipes]
      block rows = case rows of
        [] -> ["(none)"]
        _  -> [n <> " = " <> b | (n, b) <- rows]
      ls =
        [ "**defined pipelines** (compounds, snapshot-flattened at define time)"
        , ""
        , "*presets* (bot-defined; survive `img clean`):"
        , "```"
        ] ++ block presetRows ++
        [ "```"
        , ""
        , "*user* (added via `img define`; user entries shadow presets of the same name):"
        , "```"
        ] ++ block userRows ++
        [ "```" ]
  in T.intercalate "\n" ls

metaKeywords :: [T.Text]
metaKeywords = ["define", "undefine", "list", "show", "help", "clean", "profile"]

-- | A successfully-parsed meta-command.
data MetaCmd
  = MetaDefine   !T.Text !T.Text  -- name, body (literal — caller expands)
  | MetaUndefine !T.Text
  | MetaList
  | MetaShow     !T.Text
  | MetaHelp
  | MetaClean
  | MetaProfile !T.Text           -- ^ Upload the first-mentioned user's
                                  --   avatar, optionally piping it
                                  --   through the trailing pipeline.
                                  --   Carries everything after the first
                                  --   @|@ in the @img profile @user@
                                  --   text (empty for the bare form).
                                  --   The mention itself is resolved
                                  --   from 'messageMentions' in the
                                  --   handler.
  deriving (Show)

-- | Three outcomes of looking at the post-`img` text:
--
--     * 'MetaCmd' — recognised meta-command, ready to execute.
--     * 'MetaError' — text starts with a meta-keyword but the shape is
--       wrong (missing name, extra args, malformed define). We surface a
--       command-specific error instead of pretending it's a pipeline and
--       confusing the user with "unknown op".
--     * 'NotMeta' — text is a regular pipeline invocation.
data MetaParse
  = MetaCmdParsed !MetaCmd
  | MetaErrorMsg  !T.Text
  | NotMeta

imgPrefix :: T.Text
imgPrefix = "img"

-- | First eligible line's content after the @img@ token.
stripImgPrefix :: T.Text -> Maybe T.Text
stripImgPrefix raw = listToMaybe
  [ T.unwords rest
  | l <- T.lines raw
  , (w:rest) <- [T.words (T.strip l)]
  , T.toLower w == imgPrefix
  ]

-- | Inspect the @img@-stripped text. If the first token is a meta-keyword
--   we COMMIT to interpreting it as a meta-command (and surface a shape
--   error if the rest is malformed); otherwise it's a pipeline.
parseMetaCmd :: T.Text -> MetaParse
parseMetaCmd txt = case T.words (T.strip txt) of
  (w:rest) | T.toLower w == "list" -> case rest of
    []  -> MetaCmdParsed MetaList
    _   -> MetaErrorMsg "list takes no arguments"
  (w:rest) | T.toLower w == "help" -> case rest of
    []  -> MetaCmdParsed MetaHelp
    _   -> MetaErrorMsg "help takes no arguments"
  (w:rest) | T.toLower w == "clean" -> case rest of
    []  -> MetaCmdParsed MetaClean
    _   -> MetaErrorMsg "clean takes no arguments"
  (w:rest) | T.toLower w == "profile" -> case rest of
    []  -> MetaErrorMsg "profile requires a user mention: img profile @user [| <pipeline>]"
    _   ->
      -- Split on the first '|': left side is the mention text (already
      -- in messageMentions), right side is the optional trailing
      -- pipeline. The handler resolves the mention and parses the tail.
      let (_, afterPipe) = T.breakOn "|" (T.unwords rest)
          pipelineTail = if T.null afterPipe then T.empty else T.strip (T.drop 1 afterPipe)
      in MetaCmdParsed (MetaProfile pipelineTail)
  (w:rest) | T.toLower w == "show" -> case rest of
    [name] -> MetaCmdParsed (MetaShow name)
    []     -> MetaErrorMsg "show requires a name: img show <name>"
    _      -> MetaErrorMsg "show takes one name argument"
  (w:rest) | T.toLower w == "undefine" -> case rest of
    [name] -> MetaCmdParsed (MetaUndefine name)
    []     -> MetaErrorMsg "undefine requires a name: img undefine <name>"
    _      -> MetaErrorMsg "undefine takes one name argument"
  (w:rest) | T.toLower w == "define" -> case parseDefineBody (T.unwords rest) of
    Just cmd -> MetaCmdParsed cmd
    Nothing  -> MetaErrorMsg "define syntax: img define <name> = <pipeline>"
  _ -> NotMeta

-- | @<name> = <body>@. Splits on the first '=' so '=' may appear in the body
--   if needed (currently no op uses it, but future-proofing is cheap).
parseDefineBody :: T.Text -> Maybe MetaCmd
parseDefineBody rest =
  case T.breakOn "=" rest of
    (_,   "")    -> Nothing
    (lhs, eqRhs) ->
      let name = T.strip lhs
          body = T.strip (T.drop 1 eqRhs)
      in if T.null name
           then Nothing
           else Just (MetaDefine name body)

isValidNameChar :: Char -> Bool
isValidNameChar c = isAlphaNum c || c == '_' || c == '-'

-- | Build the CDN URL for a user's avatar. Animated avatars (hash
--   prefixed with @"a_"@) come back as @.gif@ so the embed plays;
--   everything else gets @.png@. Users with no custom avatar fall back
--   to the @embed/avatars/0.png@ default; the index-formula for picking
--   the right default colour depends on the legacy-vs-pomelo account
--   shape and isn't worth the snowflake-math here.
avatarUrl :: User -> T.Text
avatarUrl u = case userAvatar u of
  Just hash ->
    let ext = if "a_" `T.isPrefixOf` hash then "gif" else "png"
        uid = T.pack (show (userId u))
    in "https://cdn.discordapp.com/avatars/" <> uid <> "/" <> hash
       <> "." <> ext <> "?size=512"
  Nothing ->
    "https://cdn.discordapp.com/embed/avatars/0.png"

-- | Lowercased validated name, or a 'Left' explaining why not.
parsePipelineName :: T.Text -> Either T.Text T.Text
parsePipelineName raw =
  let s = T.toLower (T.strip raw)
  in if T.null s
       then Left "empty name"
       else if not (T.all isValidNameChar s)
              then Left ("name must be letters/digits/_/-, got: " <> raw)
              else if s `elem` reservedNames
                     then Left ("\"" <> s <> "\" is reserved (primitive op or meta-keyword)")
                     else Right s

imageDetectorAction
  :: ImageWorker
  -> SavedPipelines
  -> BotAction GlobalState
imageDetectorAction worker savedPipes = BotAction
  { botActionName = "ImageDetector"
  , matchMsg = \_ m ->
      case stripImgPrefix (messageContent m) of
        Just _  -> True
        Nothing -> False
  , runAction = \event _ -> case event of
      MessageCreate msg -> handle msg
      _                 -> return ()
  , actionMemBudget = Nothing
  }
  where
    handle msg =
      case stripImgPrefix (messageContent msg) of
        Nothing  -> return ()  -- gated by matchMsg
        Just txt ->
          let s = T.strip txt
          in case parseMetaCmd s of
               MetaCmdParsed cmd -> handleMeta msg cmd
               MetaErrorMsg  err -> reply msg err
               NotMeta           -> handlePipeline msg s

    chan = messageChannelId
    reply m t = void $ sendMessageSafe "ImageDetector" (chan m) t

    -- meta-commands ----------------------------------------------------

    handleMeta msg (MetaDefine rawName rawBody) =
      case parsePipelineName rawName of
        Left err -> reply msg ("define: " <> err)
        Right name -> defineFlow msg name rawBody

    handleMeta msg (MetaUndefine rawName) =
      case parsePipelineName rawName of
        Left err -> reply msg ("undefine: " <> err)
        Right name -> do
          removed <- liftIO (undefinePipeline savedPipes name)
          if removed
            then reply msg ("undefined \"" <> name <> "\"")
            else reply msg ("no such pipeline: \"" <> name <> "\"")

    handleMeta msg MetaList = do
      pipes <- liftIO (listPipelines savedPipes)
      reply msg (helpDefined pipes)

    handleMeta msg (MetaShow rawName) =
      case parsePipelineName rawName of
        Left err -> reply msg ("show: " <> err)
        Right name -> do
          mEntry <- liftIO (lookupPipelineOrigin savedPipes name)
          case mEntry of
            Just (body, origin) ->
              reply msg (name <> " = " <> body <> " (" <> originLabel origin <> ")")
            Nothing ->
              reply msg ("no such pipeline: \"" <> name <> "\"")

    handleMeta msg MetaHelp = do
      pipes <- liftIO (listPipelines savedPipes)
      -- Two messages so neither risks Discord's 2000-char ceiling:
      -- the primitive/meta block is fixed-size (~1.4k chars); the
      -- defined-pipelines block scales with the user's library.
      reply msg (helpPrimitivesAndMeta primitiveDocs)
      reply msg (helpDefined pipes)

    handleMeta msg MetaClean = do
      liftIO (clearUserPipelines savedPipes)
      reply msg "wiped all user-defined pipelines (presets unchanged)"

    handleMeta msg (MetaProfile pipelineTail) =
      case messageMentions msg of
        []         -> reply msg "profile: include a user mention, e.g. `img profile @user [| <ops>]`"
        (user : _) -> do
          -- Pipeline ops come from the text after the first '|' (empty
          -- → identity pipeline → just upload the avatar as PNG). We go
          -- through the worker either way so the avatar lands as a real
          -- Discord *attachment* on a fresh message, not as a URL
          -- embed. Animated avatars get JuicyPixels-decoded to a static
          -- PNG (single-frame decode path) — fine for chaining.
          expanded <- liftIO (expandPipelineText savedPipes pipelineTail)
          case resolvePipelineText expanded of
            Left err -> reply msg ("profile: pipeline error: " <> err)
            Right ops -> do
              let job = Job
                    { jobChannel = messageChannelId msg
                    , jobSource  = JobSourceUrl (avatarUrl user)
                    , jobOps     = ops
                    }
              ok <- liftIO (submitJob worker job)
              if ok
                then return ()
                else reply msg "image queue is full, try again in a moment"

    originLabel PresetPipeline = "preset"
    originLabel UserPipeline   = "user"

    -- defineFlow: expand the body against the current registry, verify
    -- that the *expanded* text parses cleanly, and only then store. This
    -- catches typos and reference-to-undefined-name at define time
    -- instead of at invoke time, and it freezes the body as a snapshot
    -- so later edits to inner pipelines don't ripple outward.
    defineFlow msg name rawBody = do
      expanded <- liftIO (expandPipelineText savedPipes rawBody)
      case resolvePipelineText expanded of
        Left err ->
          reply msg ("define: pipeline doesn't parse: " <> err)
        Right [] ->
          reply msg "define: empty pipeline body"
        Right _  -> do
          result <- liftIO (definePipeline savedPipes name expanded)
          case result of
            Right () -> reply msg ("defined \"" <> name <> "\" = " <> expanded)
            Left err -> reply msg ("define failed: " <> err)

    -- pipelines --------------------------------------------------------

    handlePipeline msg pipelineTxt = do
      expanded <- liftIO (expandPipelineText savedPipes pipelineTxt)
      case resolvePipelineText expanded of
        Left err ->
          reply msg ("pipeline parse error: " <> err)
        Right ops -> do
          -- ops may be [] (bare "img") — identity pipeline.
          -- Source resolution (attachment → reply → channel cache) is
          -- deferred to the worker via 'JobSourceMessage' so the main
          -- Discord event-handling thread stays unblocked. Used to live
          -- here and could trip the 5s outer action timeout in
          -- Main.hs on first-channel history fetches.
          let job = Job
                { jobChannel = chan msg
                , jobSource  = JobSourceMessage msg
                , jobOps     = ops
                }
          ok <- liftIO (submitJob worker job)
          if ok
            then return ()
            else reply msg "image queue is full, try again in a moment"
