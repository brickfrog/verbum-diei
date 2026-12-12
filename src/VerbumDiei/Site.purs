module VerbumDiei.Site
  ( renderArtifactPage
  , renderArchivePage
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Effect (Effect)
import Flame (Html)
import Flame.Html.Attribute as HA
import Flame.Html.Element as HE
import Flame.Renderer.String as FRS
import Flame.Types (NodeData)
import VerbumDiei.Artifact (Artifact, CommentNote, HourEntry, MarginalNote, Reading, ReadingKind, defaultHoursOfPrayer, firstReadingKind, gospelKind)

type RenderConfig =
  { assetPrefix :: String
  , homeHref :: String
  , archiveHref :: String
  , recentDates :: Array String
  , permalinkHref :: String
  }

type ArchiveConfig =
  { assetPrefix :: String
  , homeHref :: String
  , dayHrefPrefix :: String
  }

renderArtifactPage :: RenderConfig -> Artifact -> Effect String
renderArtifactPage config artifact =
  FRS.render (artifactDocument config artifact)

renderArchivePage :: ArchiveConfig -> Array String -> Effect String
renderArchivePage config dates =
  FRS.render (archiveDocument config dates)

el :: forall message. String -> Array (NodeData message) -> Array (Html message) -> Html message
el = HE.createElement

leaf :: forall message. String -> Array (NodeData message) -> Html message
leaf = HE.createElement'

txt :: forall message. String -> Html message
txt = HE.text

kindShort :: ReadingKind -> String
kindShort k =
  if k == gospelKind then "G" else "R"

kindLatin :: ReadingKind -> String
kindLatin k =
  if k == gospelKind then "Evangelium" else "Lectio"

translationHref :: String -> String
translationHref = case _ of
  "dra" -> "https://www.gutenberg.org/ebooks/8300"
  _ -> "https://www.gutenberg.org/"

lineId :: ReadingKind -> Int -> String
lineId kind n =
  kind <> "-L" <> show n

lineLabelForReading :: Reading -> Int -> String
lineLabelForReading reading n =
  fromMaybe (show n) (Array.head (Array.drop (n - 1) reading.lineRefs))

lineLabelForKind :: Array Reading -> ReadingKind -> Int -> String
lineLabelForKind readings kind n =
  case Array.find (\r -> r.kind == kind) readings of
    Nothing -> show n
    Just r -> lineLabelForReading r n

noteTarget :: ReadingKind -> Array Int -> String
noteTarget kind lines =
  case Array.head lines of
    Nothing -> "#"
    Just n -> "#" <> lineId kind n

noteHighlights :: ReadingKind -> Array Int -> String
noteHighlights kind lines =
  String.joinWith " " (lines <#> \n -> lineId kind n)

renderLinesLabel :: (ReadingKind -> Int -> String) -> ReadingKind -> Array Int -> String
renderLinesLabel lineLabel kind lines =
  kindShort kind <> " " <> String.joinWith "," (lines <#> lineLabel kind)


-- Feast keys come from romcal, so movable feasts follow the stored edition.
seasonFor :: String -> String
seasonFor season = case unit of
  _ | has "holy week" -> "holy-week"
  _ | has "lent" -> "lent"
  _ | has "easter" -> "easter"
  _ | has "advent" -> "advent"
  _ | has "christmas" -> "christmas"
  _ | has "ordinary" -> "ordinary"
  _ -> "vespers"
  where
  has word = String.contains (String.Pattern word) (String.toLower season)

emblemFor :: String -> String -> String
emblemFor season key = case key of
  "epiphany" -> "epiphany"
  "holyThursday" -> "chalice"
  "goodFriday" -> "good-friday"
  "holySaturday" -> "good-friday"
  "ascension" -> "ascension"
  "pentecostSunday" -> "pentecost"
  "corpusChristi" -> "chalice"
  "allSaints" -> "saints"
  "christTheKing" -> "saints"
  "sacredHeartOfJesus" -> "heart"
  "trinitySunday" -> "trinity"
  "baptismOfTheLord" -> "baptism"
  "assumption" -> "mary"
  "immaculateConception" -> "mary"
  "maryMotherOfGod" -> "mary"
  "annunciation" -> "mary"
  _ | season == "vespers" -> "ordinary"
    | otherwise -> season

seasonName :: String -> String
seasonName = case _ of
  "holy-week" -> "Hebdomada Sancta"
  "lent" -> "Tempus Quadragesimæ"
  "easter" -> "Tempus Paschale"
  "advent" -> "Tempus Adventus"
  "christmas" -> "Tempus Nativitatis"
  "ordinary" -> "Tempus per Annum"
  _ -> ""

hourLatin :: String -> String
hourLatin = case _ of
  "matins" -> "Ad Matutinum"
  "lauds" -> "Ad Laudes"
  "terce" -> "Ad Tertiam"
  "sext" -> "Ad Sextam"
  "none" -> "Ad Nonam"
  "vespers" -> "Ad Vesperas"
  "compline" -> "Ad Completorium"
  _ -> ""

pad2 :: Int -> String
pad2 n = if n < 10 then "0" <> show n else show n

documentHead :: forall message. String -> String -> Html message
documentHead assetPrefix pageTitle =
  el "head" []
    [ leaf "meta" [ HA.charset "utf-8" ]
    , leaf "meta" [ HA.name "viewport", HA.content "width=device-width, initial-scale=1" ]
    , el "title" [] [ txt pageTitle ]
    , leaf "link" [ HA.rel "icon", HA.href (assetPrefix <> "favicon.ico") ]
    , leaf "link" [ HA.rel "icon", HA.type' "image/png", HA.createAttribute "sizes" "32x32", HA.href (assetPrefix <> "favicon-32x32.png") ]
    , leaf "link" [ HA.rel "icon", HA.type' "image/png", HA.createAttribute "sizes" "16x16", HA.href (assetPrefix <> "favicon-16x16.png") ]
    , leaf "link" [ HA.rel "apple-touch-icon", HA.createAttribute "sizes" "180x180", HA.href (assetPrefix <> "apple-touch-icon.png") ]
    , leaf "link" [ HA.rel "stylesheet", HA.href (assetPrefix <> "styles.css") ]
    ]

link :: forall message. String -> String -> Html message
link href label = el "a" [ HA.href href ] [ txt label ]

dateNode :: forall message. String -> Html message
dateNode date = el "time" [ HA.createAttribute "datetime" date ] [ txt date ]

illumination :: forall message. String -> String -> Html message
illumination prefix emblem =
  leaf "img"
    [ HA.class' "illumination"
    , HA.src (prefix <> "illuminations.svg#" <> emblem)
    , HA.createAttribute "alt" ""
    , HA.createAttribute "width" "464"
    , HA.createAttribute "height" "128"
    ]

masthead :: forall message. String -> Array (Html message) -> Html message
masthead home items =
  el "header" []
    [ link home "Verbum Diei"
    , el "nav" [ HA.createAttribute "aria-label" "Navigation" ] items
    ]

calendar :: forall message. RenderConfig -> String -> Html message
calendar config current =
  el "details" []
    [ el "summary" [] [ txt "Calendarium ❧" ]
    , el "div" [ HA.class' "calendar" ]
        ([ link config.homeHref "Latest" ] <>
          (config.recentDates <#> \date ->
            el "a"
              [ HA.href (config.assetPrefix <> "d/" <> date <> "/")
              , HA.createAttribute "aria-current" (if date == current then "date" else "false")
              ] [ dateNode date ])
          <> [ link config.archiveHref "All days →" ])
    ]

opening :: forall message. RenderConfig -> Artifact -> String -> Html message
opening config artifact season =
  let
    days = artifact.observances.celebrations
    key = fromMaybe "" (_.key <$> Array.head days)
    name = fromMaybe "" (_.name <$> Array.head days)
    title = if String.trim name == "" then "Verbum Diei" else name
  in
    el "section" [ HA.id "observances" ]
      ([ illumination config.assetPrefix (emblemFor season key)
       , el "a" [ HA.href config.permalinkHref ] [ dateNode artifact.date ]
       , el "h1" [] [ txt title ]
       ] <> (Array.drop 1 days <#> \day -> el "p" [] [ txt day.name ])
         <> [ el "i" [ HA.lang "la" ] [ txt (seasonName season) ] ])

renderHours :: forall message. Array HourEntry -> Html message
renderHours rawHours =
  let
    rows = if Array.null rawHours then defaultHoursOfPrayer else rawHours
    hourCard h =
      el "div"
        [ HA.class' "hour-card"
        , HA.createAttribute "data-hour-key" h.key
        , HA.createAttribute "data-hour-local" (show h.hourLocal)
        , HA.createAttribute "data-minute-local" (show h.minuteLocal)
        , HA.createAttribute "data-hour-source" h.source
        ]
        [ el "div" [ HA.class' "head" ]
            [ el "span" [ HA.class' "label" ] [ txt h.label ]
            , el "span" [ HA.class' "latin-name", HA.lang "la" ] [ txt (hourLatin h.key) ]
            , el "span" [ HA.class' "time" ]
                [ txt (pad2 h.hourLocal <> ":" <> pad2 h.minuteLocal) ]
            ]
        , el "div" [ HA.class' "prayer", HA.lang (if h.source == "breviarium" then "es" else "en") ] [ txt h.prayer ]
        ]
  in
    el "section" [ HA.id "hours-of-prayer", HA.createAttribute "aria-label" "Hours of prayer" ]
      [ el "div" [ HA.id "hours-cards", HA.createAttribute "aria-live" "polite" ] (rows <#> hourCard) ]

renderReading
  :: forall message
   . Reading
  -> Array MarginalNote
  -> Html message
renderReading reading marginalia =
  let
    notesForKind = Array.filter (\n -> n.readingKind == reading.kind) marginalia
    notesByLineIdx = \i ->
      Array.find (\n -> Array.elem (i + 1) n.lines) notesForKind

    verseRows =
      reading.lines # Array.mapWithIndex \i lineText ->
        let
          n = i + 1
          id_ = lineId reading.kind n
          label = lineLabelForReading reading n
          maybeNote = notesByLineIdx i
          verseEl =
            el "p"
              [ HA.class' "verse"
              , HA.id id_
              , HA.createAttribute "data-line-ref" label
              ]
              [ el "span" [ HA.class' "vn" ] [ txt label ]
              , el "span" [ HA.class' "vt" ] [ txt lineText ]
              ]
          gutterChildren = case maybeNote of
            Nothing -> []
            Just note ->
              [ el "a"
                  [ HA.class' "gutter-note"
                  , HA.href ("#" <> id_)
                  ]
                  [ el "span" [ HA.class' "manicule" ] [ txt "☞" ]
                  , el "span" [ HA.class' "ref-tag" ]
                      [ txt (kindShort reading.kind <> " " <> label) ]
                  , el "span" [] [ txt note.text ]
                  ]
              ]
        in
          el "div" [ HA.class' "verse-row" ] ([ verseEl ] <> gutterChildren)

    panelId = if reading.kind == gospelKind then "reading-gospel" else "reading-first"
  in
    el "section" [ HA.class' "reading", HA.id panelId ]
      [ el "h2" [ HA.lang "la" ] [ txt (kindLatin reading.kind) ]
      , el "p" [ HA.class' "reference" ] [ txt reading.reference ]
      , el "p" [ HA.class' "heading" ] [ txt reading.heading ]
      , el "div" [ HA.class' (if Array.null notesForKind then "scripture" else "scripture annotated") ] verseRows
      ]

renderCommentary :: forall message. Artifact -> Array (Html message)
renderCommentary artifact =
  let
    c = artifact.commentary
    lineLabel = lineLabelForKind artifact.readings
    synthesisNode =
      if String.trim c.synthesis == "" then []
      else [ el "p" [ HA.class' "synthesis" ] [ txt c.synthesis ] ]

    commentNoteItem :: ReadingKind -> CommentNote -> Html message
    commentNoteItem kind note =
      el "li" []
        [ el "a"
            [ HA.class' "note-ref"
            , HA.href (noteTarget kind note.lines)
            , HA.createAttribute "data-hl" (noteHighlights kind note.lines)
            ]
            [ txt (renderLinesLabel lineLabel kind note.lines) ]
        , el "span" [ HA.class' "note-text" ] [ txt note.text ]
        ]

    columnNode kind heading notes =
      if Array.null notes then []
      else
        [ el "h3" [] [ txt heading ]
        , el "ul" [] (notes <#> commentNoteItem kind)
        ]

    essay heading body =
      if String.trim body == "" then []
      else [ el "h3" [] [ txt heading ] ] <>
        (String.split (String.Pattern "\n\n") body <#> \paragraph -> el "p" [] [ txt paragraph ])

    bodyNodes =
      synthesisNode
        <> columnNode firstReadingKind "In Lectionem" c.reading
        <> columnNode gospelKind "In Evangelium" c.gospel
        <> essay "Lectio Heterodoxa" c.excursus
        <> essay "Semina Verbi" c.seminaVerbi
  in
    if Array.null bodyNodes then []
    else [ el "section" [ HA.id "commentary" ]
      ([ el "h2" [] [ txt "Glossa" ]
       , el "p" [ HA.class' "disclosure" ] [ txt "AI-generated reflections for meditation." ]
       ] <> bodyNodes) ]

renderFooter :: forall message. Artifact -> Html message
renderFooter artifact =
  let
    meta = artifact.observances.meta
    context = String.joinWith " · " (Array.filter (_ /= "") [ meta.season, meta.cycle, meta.psalterWeek ])
    source = if artifact.source.itemUrl == "" then [] else [ link artifact.source.itemUrl "Vatican News" ]
    translation = case Array.head artifact.readings of
      Nothing -> []
      Just r -> [ link (translationHref r.translation.id) (r.translation.name <> " · Public Domain") ]
  in
    el "footer" []
      [ el "p" [] [ txt context ]
      , el "div" [] (translation <> source <>
          [ link "https://github.com/romcal/romcal" "romcal"
          , link "https://github.com/DavidLara/breviarium" "breviarium"
          , link "https://github.com/brickfrog/verbum-diei" "Source"
          ])
      , el "p" [ HA.class' "explicit" ] [ txt "Explicit Liber · Deo Gratias" ]
      ]

document :: String -> String -> String -> Array (Html Unit) -> Html Unit
document prefix title palette nodes =
  el "html" [ HA.lang "en", HA.createAttribute "data-palette" palette ]
    [ documentHead prefix title
    , el "body" []
        [ el "main" [ HA.createAttribute "data-asset-prefix" prefix ] nodes
        , el "script" [ HA.src (prefix <> "app.js"), HA.createAttribute "defer" "defer" ] []
        ]
    ]

artifactDocument :: RenderConfig -> Artifact -> Html Unit
artifactDocument config artifact =
  let
    season = seasonFor artifact.observances.meta.season
    commentary = renderCommentary artifact
    readings = Array.mapMaybe (\kind -> Array.find (\r -> r.kind == kind) artifact.readings)
      [ firstReadingKind, gospelKind ]
    jumps = (readings <#> \r ->
      link (if r.kind == gospelKind then "#reading-gospel" else "#reading-first") (kindLatin r.kind))
      <> (if Array.null commentary then [] else [ link "#commentary" "Glossa" ])
    notice = if Array.null artifact.marginalia then []
      else [ el "p" [ HA.class' "disclosure" ] [ txt "Margin notes are AI-generated for meditation." ] ]
  in
    document config.assetPrefix ("Verbum Diei · " <> artifact.date) season
      ([ masthead config.homeHref (jumps <> [ calendar config artifact.date ])
       , opening config artifact season
       , renderHours artifact.hoursOfPrayer
       ] <> notice <> (readings <#> \r -> renderReading r artifact.marginalia)
         <> commentary <> [ renderFooter artifact ])

archiveDocument :: ArchiveConfig -> Array String -> Html Unit
archiveDocument config dates =
  document config.assetPrefix "Calendarium · Verbum Diei" "vespers"
    [ masthead config.homeHref [ link config.homeHref "Latest" ]
    , illumination config.assetPrefix "ordinary"
    , el "h1" [] [ txt "Calendarium" ]
    , if Array.null dates then el "p" [] [ txt "No readings yet." ]
      else el "ul" [ HA.class' "archive" ] (dates <#> \date ->
        el "li" [] [ el "a" [ HA.href (config.dayHrefPrefix <> date <> "/") ] [ dateNode date ] ])
    ]
