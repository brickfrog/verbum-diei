module Main where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Argonaut.Core (jsonEmptyObject)
import Data.Argonaut.Encode ((:=), (~>))
import Data.Argonaut.Decode (printJsonDecodeError)
import Data.Array as Array
import Data.Char as Char
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split)
import Data.String as String
import Data.String.Common (trim)
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (Aff, attempt, launchAff_)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Exception (error, message, try)
import Node.Process as Process
import VerbumDiei.Artifact (Artifact, Commentary, HourEntry, Reading, ReadingKind, decodeStoredArtifact, defaultHoursOfPrayer, encodeArtifact, firstReadingKind, gospelKind)
import VerbumDiei.Bible (fetchBibleReading)
import VerbumDiei.Breviarium (OfficeOption, OfficePayload, getOfficePayload)
import VerbumDiei.Fs (appendTextFile, ensureDir, readDir, readTextFile, writeTextFile)
import VerbumDiei.Http (fetchText)
import VerbumDiei.Json (stringifyPretty)
import VerbumDiei.Observances (getObservances)
import VerbumDiei.OpenAI (callOpenAiExcursus, callOpenAiSeminaVerbi, callOpenAiStructured, callOpenAiTranslation, encodeLlmOutput)
import VerbumDiei.Prompts (heterodoxPrompt, hoursTranslationPrompt, llmInstructions, seminaVerbiPrompt)
import VerbumDiei.Rss (FeedItem, FeedReading, parseWordOfDayFeed)
import VerbumDiei.Site (renderArchivePage, renderArtifactPage)
import VerbumDiei.Util (nowIso, sha256Hex)

main :: Effect Unit
main = do
  launchAff_ run

rssUrl :: String
rssUrl = "https://www.vaticannews.va/en/word-of-the-day.rss.xml"

run :: Aff Unit
run = do
  args <- liftEffect Process.argv
  envDate <- liftEffect $ Process.lookupEnv "VERBUM_DATE"
  envOverrides <- liftEffect $ Process.lookupEnv "VERBUM_OVERRIDES"
  let targetDate = firstNonEmpty (argValue "--date" args) envDate
  let preflightOnly = hasFlag "--preflight" args || hasFlag "--check" args
  let overrides = collectOverrides args <> parseOverridesEnv envOverrides

  log "Fetching Vatican News RSS…"
  rssXml <- fetchText rssUrl
  let feed = parseWordOfDayFeed rssXml

  if preflightOnly then do
    preflightFeed overrides targetDate feed.items
  else do
    item <- case selectFeedItem targetDate feed.items of
      Left e -> throwError (error e)
      Right it -> pure it

    readings <- fetchReadings overrides item
    event <- liftEffect $ Process.lookupEnv "GITHUB_EVENT_NAME"
    output <- liftEffect $ Process.lookupEnv "GITHUB_OUTPUT"
    skip <- case scheduledOutput event output targetDate overrides of
      Nothing -> pure false
      Just path -> liftEffect do
        published <- alreadyPublished ".published" item readings
        when published $ appendTextFile path "skipped=true\n"
        pure published
    if skip then log ("Preserving complete published edition for " <> item.date <> ".")
    else generateEdition item readings

-- Only the scheduled workflow may skip publication; explicit corrections
-- and ordinary local or manual workflow runs always regenerate.
scheduledOutput :: Maybe String -> Maybe String -> Maybe String -> Array Override -> Maybe String
scheduledOutput event output targetDate overrides
  | event == Just "schedule" && targetDate == Nothing && Array.null overrides =
      output >>= \path -> if trim path == "" then Nothing else Just path
  | otherwise = Nothing

alreadyPublished :: String -> FeedItem -> Array Reading -> Effect Boolean
alreadyPublished directory item readings = do
  files <- try do
    raw <- readTextFile (directory <> "/data/" <> item.date <> ".json")
    html <- readTextFile (directory <> "/d/" <> item.date <> "/index.html")
    pure { raw, html }
  pure case files of
    Right { raw, html } | String.contains (Pattern ("<title>Verbum Diei · " <> item.date <> "</title>")) html ->
      case decodeStoredArtifact raw of
        Right artifact ->
          artifact.date == item.date
            && artifact.source.guid == item.guid
            && artifact.readings == readings
            && not (Array.null readings)
            && trim artifact.commentary.synthesis /= ""
            && trim artifact.commentary.excursus /= ""
            && trim artifact.commentary.seminaVerbi /= ""
            && Array.all (\name -> Array.any (\call -> call.name == name && call.outputSha256 /= "") artifact.llm.calls)
                [ "analysis", "heterodox_reading", "semina_verbi" ]
        Left _ -> false
    _ -> false

generateEdition :: FeedItem -> Array Reading -> Aff Unit
generateEdition item readings = do
    observances <- liftEffect $ getObservances item.date

    generatedAt <- liftEffect nowIso

    openAiKeyRaw <- liftEffect $ Process.lookupEnv "OPENAI_API_KEY"
    let openAiKey = openAiKeyRaw >>= \k -> if trim k == "" then Nothing else Just k
    model <- liftEffect $ fromMaybe "gpt-5.2" <$> preferredModel
    translateHours <- liftEffect shouldTranslateHours
    let hoursTranslationKey = if translateHours then openAiKey else Nothing
    hoursOfPrayer <- buildHoursOfPrayer item.date model hoursTranslationKey

    { marginalia, commentary, calls } <- case openAiKey of
      Nothing -> do
        log "OPENAI_API_KEY not set; skipping LLM generation."
        pure
          { marginalia: []
          , commentary: emptyCommentary
          , calls: []
          }
      Just _ -> do
        let input = renderPromptInput readings
        log "Generating marginalia + commentary (structured)…"

        analysisResult <-
          attempt $
            callOpenAiStructured
              { model
              , instructions: llmInstructions
              , input
              , temperature: 0.2
              }

        base <- case analysisResult of
          Left e -> do
            log ("OpenAI analysis failed; continuing without marginalia/commentary. " <> show e)
            pure
              { marginalia: []
              , commentary: emptyCommentary
              , calls: []
              }
          Right llmOutput -> do
            let sanitized = sanitizeLlmOutput readings llmOutput

            llmInputSha <- liftEffect $ sha256Hex (llmInstructions <> "\n\n" <> input)
            llmOutputSha <- liftEffect $ sha256Hex (stringifyPretty (encodeLlmOutput sanitized))

            pure
              { marginalia: sanitized.marginalia
              , commentary: sanitized.commentary
              , calls:
                  [ { name: "analysis"
                    , model
                    , inputSha256: llmInputSha
                    , outputSha256: llmOutputSha
                    }
                  ]
              }

        log "Generating heterodox reading…"

        excursusResult <-
          attempt $
            callOpenAiExcursus
              { model
              , instructions: heterodoxPrompt
              , input
              , temperature: 0.7
              }

        withExcursus <- case excursusResult of
          Left e -> do
            log ("OpenAI heterodox reading failed; continuing without heterodox reading. " <> show e)
            pure base
          Right excursusText -> do
            let heterodoxText = trim excursusText
            llmInputSha <- liftEffect $ sha256Hex (heterodoxPrompt <> "\n\n" <> input)
            llmOutputSha <- liftEffect $ sha256Hex heterodoxText
            pure base
              { commentary = base.commentary { excursus = heterodoxText }
              , calls =
                  base.calls
                    <> [ { name: "heterodox_reading"
                         , model
                         , inputSha256: llmInputSha
                         , outputSha256: llmOutputSha
                         }
                       ]
              }

        log "Generating semina verbi…"

        seminaResult <-
          attempt $
            callOpenAiSeminaVerbi
              { model
              , instructions: seminaVerbiPrompt
              , input
              , temperature: 0.6
              }

        case seminaResult of
          Left e -> do
            log ("OpenAI semina verbi failed; continuing without semina verbi. " <> show e)
            pure withExcursus
          Right seminaText -> do
            let seminaVerbi = trim seminaText
            llmInputSha <- liftEffect $ sha256Hex (seminaVerbiPrompt <> "\n\n" <> input)
            llmOutputSha <- liftEffect $ sha256Hex seminaVerbi
            pure withExcursus
              { commentary = withExcursus.commentary { seminaVerbi = seminaVerbi }
              , calls =
                  withExcursus.calls
                    <> [ { name: "semina_verbi"
                         , model
                         , inputSha256: llmInputSha
                         , outputSha256: llmOutputSha
                         }
                       ]
              }

    let artifact =
          { date: item.date
          , source:
              { rssUrl
              , itemUrl: item.guid
              , title: item.title
              , guid: item.guid
              }
          , observances
          , readings
          , hoursOfPrayer
          , marginalia
          , commentary
          , llm:
              { generatedAt
              , calls
              }
          }

    liftEffect $ writeOutputs "public" artifact

officeOptionsForKey :: OfficePayload -> String -> Array OfficeOption
officeOptionsForKey payload = case _ of
  "matins" -> payload.officium
  "lauds" -> payload.laudes
  "terce" -> payload.tertia
  "sext" -> payload.sexta
  "none" -> payload.nona
  "vespers" -> payload.vesperae
  "compline" -> payload.completorium
  _ -> []

cyclePriority :: String -> Int
cyclePriority cycleCode =
  let
    cycleUpper = String.toUpper cycleCode
  in
    if String.contains (Pattern "MEMORY_PROPER") cycleUpper then 5
    else if String.contains (Pattern "MEMORY") cycleUpper then 4
    else if String.contains (Pattern "SOLEMNITY") cycleUpper then 3
    else if String.contains (Pattern "FEAST") cycleUpper then 2
    else if cycleUpper == "ANY" then 0
    else 1

officeOptionText :: OfficeOption -> String
officeOptionText option =
  let
    finalPrayer = trim option.finalPrayer
  in
    if finalPrayer /= "" then finalPrayer else trim option.reading

preferOfficeOption :: OfficeOption -> OfficeOption -> Boolean
preferOfficeOption candidate incumbent =
  let
    candidatePriority = cyclePriority candidate.cycle
    incumbentPriority = cyclePriority incumbent.cycle
    candidateText = officeOptionText candidate
    incumbentText = officeOptionText incumbent
  in
    if candidatePriority > incumbentPriority then true
    else if candidatePriority < incumbentPriority then false
    else if candidateText /= "" && incumbentText == "" then true
    else if candidateText == "" && incumbentText /= "" then false
    else CodeUnits.length candidateText > CodeUnits.length incumbentText

choosePreferredOption :: Array OfficeOption -> Maybe OfficeOption
choosePreferredOption options =
  options # Array.foldl step Nothing
  where
  step :: Maybe OfficeOption -> OfficeOption -> Maybe OfficeOption
  step Nothing option = Just option
  step (Just incumbent) option =
    if preferOfficeOption option incumbent then
      Just option
    else
      Just incumbent

renderTranslationInput :: String -> OfficeOption -> String -> String
renderTranslationInput officeLabel option text =
  String.joinWith "\n" $
    Array.filter (_ /= "")
      [ "Office: " <> officeLabel
      , if option.id == "" then "" else "Breviarium id: " <> option.id
      , if option.cycle == "" then "" else "Cycle: " <> option.cycle
      , if option.readingRef == "" then "" else "Reference: " <> option.readingRef
      , ""
      , "Spanish text:"
      , text
      ]

translateOfficePrayer
  :: Maybe String
  -> String
  -> String
  -> Maybe OfficeOption
  -> String
  -> Aff { prayer :: String, translated :: Boolean }
translateOfficePrayer openAiKey model officeLabel maybeOption sourcePrayer =
  case openAiKey of
    Nothing -> pure { prayer: sourcePrayer, translated: false }
    Just _ ->
      case maybeOption of
        Nothing -> pure { prayer: sourcePrayer, translated: false }
        Just option -> do
          translationResult <-
            attempt $
              callOpenAiTranslation
                { model
                , instructions: hoursTranslationPrompt
                , input: renderTranslationInput officeLabel option sourcePrayer
                , temperature: 0.0
                }

          case translationResult of
            Left e -> do
              log ("OpenAI translation failed for " <> officeLabel <> "; keeping Breviarium Spanish. " <> show e)
              pure { prayer: sourcePrayer, translated: false }
            Right translatedText -> do
              let clean = trim translatedText
              if clean == "" then
                pure { prayer: sourcePrayer, translated: false }
              else
                pure { prayer: clean, translated: true }

buildHoursOfPrayer :: String -> String -> Maybe String -> Aff (Array HourEntry)
buildHoursOfPrayer dateIso model openAiKey = do
  breviariumResult <- attempt (getOfficePayload dateIso)
  case breviariumResult of
    Left e -> do
      log ("Breviarium lookup failed; using fallback hours. " <> show e)
      pure defaultHoursOfPrayer
    Right payload ->
      defaultHoursOfPrayer # traverse \fallbackRow -> do
        let
          chosen = choosePreferredOption (officeOptionsForKey payload fallbackRow.key)
          chosenPrayer = case chosen of
            Nothing -> fallbackRow.prayer
            Just option ->
              let picked = officeOptionText option
              in if picked == "" then fallbackRow.prayer else picked

        translated <- translateOfficePrayer openAiKey model fallbackRow.label chosen chosenPrayer
        let
          sourceTag = case chosen of
            Nothing -> "fallback"
            Just _ ->
              if translated.translated then "breviarium+openai" else "breviarium"
        pure fallbackRow { prayer = translated.prayer, source = sourceTag }

fetchReadings :: Array Override -> FeedItem -> Aff (Array Reading)
fetchReadings overrides item = do
  item.readings # traverse \r -> do
    ref <- resolveReference overrides r
    api <- fetchBibleReading ref
    pure
      { kind: readingKindFromString r.kind
      , heading: r.heading
      , reference: api.reference
      , bibleApiReference: ref
      , translation: api.translation
      , lineRefs: api.lineRefs
      , lines: api.lines
      }

-- | Pick the single feed item that `generate` would publish: the date target
-- | when given, otherwise the newest (head) item.
selectFeedItem :: Maybe String -> Array FeedItem -> Either String FeedItem
selectFeedItem targetDate items = do
  item <- case targetDate of
    Nothing ->
      case Array.head items of
        Nothing -> Left "RSS feed had no items"
        Just it -> Right it
    Just d ->
      case Array.find (\it -> it.date == d) items of
        Nothing -> Left ("No RSS item matched date " <> d)
        Just it -> Right it
  if not (isIsoDate item.date) then Left ("Invalid date in RSS item " <> item.guid)
  else if Array.null item.readings then Left ("No readings found for " <> item.date)
  else if not (Array.any (\r -> r.kind == "first") item.readings) then
    Left ("No first reading found for " <> item.date)
  else if not (Array.any (\r -> r.kind == "gospel") item.readings) then
    Left ("No Gospel found for " <> item.date)
  else Right item

-- | Preflight gates only on the item that will actually be published (the head,
-- | or `--date`). Other feed items are still checked, but a broken one is merely
-- | reported, not fatal -- otherwise a stale upstream typo in any of the ~15
-- | windowed items would block every subsequent run until it scrolls out.
preflightFeed :: Array Override -> Maybe String -> Array FeedItem -> Aff Unit
preflightFeed overrides targetDate items = do
  target <- case selectFeedItem targetDate items of
    Left e -> throwError (error e)
    Right it -> pure it
  let label it = if it.date == "" then it.title else it.date
  log
    ( "Preflight: validating " <> show (Array.length items)
        <> " feed item(s); publish target = "
        <> label target
        <> "…"
    )
  results <- items # traverse \item -> do
    checks <- item.readings # traverse \r -> do
      ref <- resolveReference overrides r
      res <- attempt (fetchBibleReading ref)
      pure { kind: r.kind, ref, result: res }
    pure { item, checks }

  let
    failures =
      results # Array.concatMap \entry ->
        entry.checks # Array.mapMaybe \check ->
          case check.result of
            Left e ->
              Just
                { guid: entry.item.guid
                , date: entry.item.date
                , title: entry.item.title
                , kind: check.kind
                , ref: check.ref
                , err: message e
                }
            Right _ -> Nothing

    formatFailure f =
      let
        lbl = if f.date == "" then f.title else f.date <> " " <> f.title
      in
        "- " <> lbl <> " (" <> f.kind <> " " <> f.ref <> "): " <> f.err

    targetFailures = failures # Array.filter (\f -> f.guid == target.guid)
    otherFailures = failures # Array.filter (\f -> f.guid /= target.guid)

  when (not (Array.null otherFailures)) $
    log
      ( "Preflight: ignoring " <> show (Array.length otherFailures)
          <> " unresolved reference(s) in non-target feed item(s):\n"
          <> String.joinWith "\n" (otherFailures <#> formatFailure)
      )

  if Array.null targetFailures then
    log ("Preflight OK: publish target " <> label target <> " resolved.")
  else
    throwError (error ("Preflight failed for publish target:\n" <> String.joinWith "\n" (targetFailures <#> formatFailure)))

readingKindFromString :: String -> ReadingKind
readingKindFromString = case _ of
  "gospel" -> gospelKind
  _ -> firstReadingKind

preferredModel :: Effect (Maybe String)
preferredModel = do
  let
    normalize m =
      m >>= \s -> case trim s of
        "" -> Nothing
        t -> Just t

  explicit <- normalize <$> Process.lookupEnv "VERBUM_OPENAI_MODEL"
  case explicit of
    Just m -> pure (Just m)
    Nothing -> normalize <$> Process.lookupEnv "OPENAI_MODEL"

shouldTranslateHours :: Effect Boolean
shouldTranslateHours = do
  raw <- Process.lookupEnv "VERBUM_TRANSLATE_HOURS"
  pure $ case raw of
    Nothing -> true
    Just value ->
      let normalized = String.toLower (trim value)
      in
        normalized /= "0"
          && normalized /= "false"
          && normalized /= "no"
          && normalized /= "off"

renderPromptInput :: Array Reading -> String
renderPromptInput readings =
  String.joinWith "\n\n" $
    readings <#> \r ->
      let
        header =
          case r.kind of
            k | k == gospelKind -> "[GOSPEL]"
            _ -> "[READING]"
        numbered =
          r.lines
            # Array.mapWithIndex \i line -> String.joinWith "" [ show (i + 1), ". ", line ]
      in
        String.joinWith "\n"
          [ header
          , r.heading
          , r.reference
          , String.joinWith "\n" numbered
          ]

emptyCommentary :: Commentary
emptyCommentary =
  { reading: []
  , gospel: []
  , synthesis: ""
  , excursus: ""
  , seminaVerbi: ""
  }

sanitizeLlmOutput
  :: Array Reading
  -> { marginalia :: Array { readingKind :: ReadingKind, lines :: Array Int, text :: String }
     , commentary :: Commentary
     }
  -> { marginalia :: Array { readingKind :: ReadingKind, lines :: Array Int, text :: String }
     , commentary :: Commentary
     }
sanitizeLlmOutput readings llmOutput =
  let
    maxLinesFor kind =
      case Array.find (\r -> r.kind == kind) readings of
        Nothing -> 0
        Just r -> Array.length r.lines

    normalizeLineRefs max =
      Array.filter (\n -> n >= 1 && n <= max)
        >>> Array.nub
        >>> Array.sort

    fixMarginalNote note =
      let
        max = maxLinesFor note.readingKind
        refs = normalizeLineRefs max note.lines
      in
        note { lines = refs, text = trim note.text }

    marginalia =
      llmOutput.marginalia
        <#> fixMarginalNote
        # Array.filter (\n -> n.text /= "" && Array.length n.lines > 0)

    firstMax = maxLinesFor firstReadingKind
    gospelMax = maxLinesFor gospelKind

    fixCommentNote max note =
      note { lines = normalizeLineRefs max note.lines, text = trim note.text }

    commentary =
      { reading:
          llmOutput.commentary.reading
            <#> fixCommentNote firstMax
            # Array.filter (\n -> n.text /= "" && Array.length n.lines > 0)
      , gospel:
          llmOutput.commentary.gospel
            <#> fixCommentNote gospelMax
            # Array.filter (\n -> n.text /= "" && Array.length n.lines > 0)
      , synthesis: trim llmOutput.commentary.synthesis
      , excursus: trim llmOutput.commentary.excursus
      , seminaVerbi: trim llmOutput.commentary.seminaVerbi
      }
  in
    { marginalia, commentary }

isAsciiDigit :: Char -> Boolean
isAsciiDigit c =
  let
    code = Char.toCharCode c
  in
    code >= 48 && code <= 57

allDigits :: String -> Boolean
allDigits =
  CodeUnits.toCharArray >>> Array.all isAsciiDigit

isIsoDate :: String -> Boolean
isIsoDate s =
  case split (Pattern "-") s of
    [ y, m, d ] ->
      CodeUnits.length y == 4
        && CodeUnits.length m == 2
        && CodeUnits.length d == 2
        && allDigits y
        && allDigits m
        && allDigits d
    _ -> false

extractDateFromDataFilename :: String -> Maybe String
extractDateFromDataFilename filename =
  case CodeUnits.stripSuffix (Pattern ".json") filename of
    Just base | isIsoDate base -> Just base
    _ -> Nothing

listDataDates :: String -> Effect (Array String)
listDataDates directory = do
  entries <- readDir directory
  pure $
    entries
      # Array.mapMaybe extractDateFromDataFilename
      # Array.sort
      # Array.reverse

writeOutputs :: String -> Artifact -> Effect Unit
writeOutputs directory artifact = do
  let json = stringifyPretty (encodeArtifact artifact)

  let dataDir = directory <> "/data"
  ensureDir dataDir
  ensureDir (directory <> "/archive")
  writeTextFile (dataDir <> "/" <> artifact.date <> ".json") json

  dates <- listDataDates dataDir
  let archiveJson =
        stringifyPretty $
          "dates" := dates
            ~> jsonEmptyObject

  archiveHtml <-
    renderArchivePage
      { assetPrefix: "../"
      , homeHref: "../"
      , dayHrefPrefix: "../d/"
      }
      dates

  let recentDates = Array.take 14 dates
  for_ dates \date -> do
    day <- if date == artifact.date then pure artifact
      else do
        let path = dataDir <> "/" <> date <> ".json"
        raw <- readTextFile path
        case decodeStoredArtifact raw of
          Left err -> throwError (error (path <> ": " <> printJsonDecodeError err))
          Right stored | stored.date == date -> pure stored
          Right _ -> throwError (error ("Date mismatch in " <> path))

    let
      writePage pageDir assetPrefix permalinkHref = do
        ensureDir pageDir
        html <- renderArtifactPage
          { assetPrefix, recentDates, permalinkHref
          , homeHref: if assetPrefix == "" then "./" else assetPrefix
          , archiveHref: assetPrefix <> "archive/"
          }
          day
        writeTextFile (pageDir <> "/index.html") html

    writePage (directory <> "/d/" <> date) "../../" "./"
    writePage (directory <> "/" <> date) "../" ("../d/" <> date <> "/")
    when (Array.head dates == Just date) $
      writePage directory "" ("d/" <> date <> "/")

  writeTextFile (dataDir <> "/archive.json") archiveJson
  writeTextFile (directory <> "/archive/index.html") archiveHtml

  log ("Rendered " <> show (Array.length dates) <> " days and the archive.")

argValue :: String -> Array String -> Maybe String
argValue key argv =
  case Array.findIndex (_ == key) argv of
    Just i -> Array.index argv (i + 1)
    Nothing -> findEquals key argv

hasFlag :: String -> Array String -> Boolean
hasFlag key argv =
  case Array.findIndex (_ == key) argv of
    Just _ -> true
    Nothing -> false

findEquals :: String -> Array String -> Maybe String
findEquals key argv =
  argv
    # Array.findMap \arg -> case split (Pattern "=") arg of
        [ k, v ] | k == key -> Just v
        _ -> Nothing

-- | A manual correction for a Bible reference, used to recover from upstream
-- | feed typos (e.g. a citation printed as "Matthew 4:24-34" when the quoted
-- | gospel is plainly Matthew 6:24-34). Supplied via repeatable
-- | `--override "FROM=TO"` flags.
type Override = { from :: String, to :: String }

-- | Collect every `--override "FROM=TO"` pair from argv (space-separated form).
collectOverrides :: Array String -> Array Override
collectOverrides argv =
  argv
    # Array.mapWithIndex (\i arg -> if arg == "--override" then Array.index argv (i + 1) else Nothing)
    # Array.catMaybes
    # Array.mapMaybe parseOverride

-- | Parse overrides from the VERBUM_OVERRIDES env var, so CI (where threading
-- | args through chained npm scripts is fragile) can supply them. Multiple
-- | specs are separated by newlines or ';'.
parseOverridesEnv :: Maybe String -> Array Override
parseOverridesEnv = case _ of
  Nothing -> []
  Just raw ->
    split (Pattern "\n") raw
      # Array.concatMap (split (Pattern ";"))
      # Array.mapMaybe parseOverride

-- | First of two optional strings that is present and non-blank (after trim).
firstNonEmpty :: Maybe String -> Maybe String -> Maybe String
firstNonEmpty a b =
  case a of
    Just s | trim s /= "" -> Just (trim s)
    _ -> b >>= \s -> if trim s == "" then Nothing else Just (trim s)

-- | Parse a single "FROM=TO" spec, splitting on the first '=' so the FROM side
-- | (which contains ':' and digits but no '=') survives intact.
parseOverride :: String -> Maybe Override
parseOverride raw =
  case String.indexOf (Pattern "=") raw of
    Just idx ->
      let
        from = trim (String.take idx raw)
        to = trim (String.drop (idx + 1) raw)
      in
        if from == "" || to == "" then Nothing else Just { from, to }
    Nothing -> Nothing

-- | Manual overrides match the original normalized citation and win over any
-- | built-in reading correction, even when intentionally overriding to itself.
resolveReference :: Array Override -> FeedReading -> Aff String
resolveReference overrides reading = do
  let orig = reading.bibleApiReference
  case Array.find (\o -> o.from == trim orig) overrides of
    Just override -> do
      when (override.to /= orig) $ log ("Override: \"" <> orig <> "\" -> \"" <> override.to <> "\"")
      pure override.to
    Nothing -> do
      let ref = fromMaybe orig reading.draReference
      when (ref /= orig) $ log ("DRA versification: \"" <> orig <> "\" -> \"" <> ref <> "\"")
      pure ref
