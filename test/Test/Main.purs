module Test.Main where

import Prelude

import Control.Monad.Error.Class (throwError)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains)
import Effect (Effect)
import Effect.Aff (Aff, attempt, bracket, launchAff_)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Exception (error)
import Main (alreadyPublished, emptyCommentary, fetchReadings, renderPromptInput, scheduledOutput, selectFeedItem, writeOutputs)
import Node.FS.Sync as FS
import VerbumDiei.Fs (readTextFile)
import VerbumDiei.Bible (fetchBibleReading)
import VerbumDiei.Observances (getObservances)
import VerbumDiei.Site (renderArtifactPage)
import VerbumDiei.Rss (parseWordOfDayFeed)

main :: Effect Unit
main = do
  launchAff_ do
    test "keeps the latest homepage and static permalinks after a backfill" do
      let edition date =
            { date, source: { guid: "", title: "", itemUrl: "", rssUrl: "" }
            , observances: { meta: { season: "", cycle: "", psalterWeek: "" }, celebrations: [] }
            , readings: [], hoursOfPrayer: [], marginalia: [], commentary: emptyCommentary
            , llm: { generatedAt: "", calls: [] }
            }
      bracket (liftEffect $ FS.mkdtemp "test-site-")
        (\dir -> liftEffect $ FS.rm' dir { recursive: true, force: true, maxRetries: 0, retryDelay: 0 }) \dir -> do
          liftEffect $ writeOutputs dir (edition "2026-11-27")
          liftEffect $ writeOutputs dir (edition "2026-11-26")
          for_ [ { path: "/index.html", date: "2026-11-27" }
               , { path: "/d/2026-11-27/index.html", date: "2026-11-27" }
               , { path: "/2026-11-26/index.html", date: "2026-11-26" }
               ] \page -> do
            html <- liftEffect $ readTextFile (dir <> page.path)
            assertEqual page.path true (contains (Pattern ("<title>Verbum Diei · " <> page.date <> "</title>")) html)

    test "only an ordinary scheduled run can preserve a published edition" do
      let output = Just "step-output"
      let scheduled = Just "schedule"
      assertEqual "scheduled" output (scheduledOutput scheduled output Nothing [])
      assertEqual "manual" Nothing (scheduledOutput (Just "workflow_dispatch") output Nothing [])
      assertEqual "date" Nothing (scheduledOutput scheduled output (Just "2026-12-01") [])
      assertEqual "correction" Nothing (scheduledOutput scheduled output Nothing [ { from: "John 1:1", to: "John 1:2" } ])
      assertEqual "missing output" Nothing (scheduledOutput scheduled Nothing Nothing [])

    test "preserves a complete matching edition and retries a changed or incomplete edition" do
      let item =
            { date: "2026-12-01", guid: "test-source", title: "", pubDate: "", descriptionHtml: "", readings: [] }
      let reading =
            { kind: "gospel", heading: "", reference: "John 1:1", bibleApiReference: "John 1:1"
            , translation: { id: "test", name: "", note: "" }, lineRefs: [ "1" ], lines: [ "verse" ]
            }
      let commentary = emptyCommentary { synthesis = "summary", excursus = "reading", seminaVerbi = "seeds" }
      let calls = [ "analysis", "heterodox_reading", "semina_verbi" ] <#>
            \name -> { name, model: "example", inputSha256: "input", outputSha256: "output" }
      let artifact =
            { date: item.date, source: { guid: item.guid, title: "", itemUrl: "", rssUrl: "" }
            , observances: { meta: { season: "", cycle: "", psalterWeek: "" }, celebrations: [] }
            , readings: [ reading ], hoursOfPrayer: [], marginalia: [], commentary
            , llm: { generatedAt: "", calls }
            }
      bracket (liftEffect $ FS.mkdtemp "test-published-")
        (\dir -> liftEffect $ FS.rm' dir { recursive: true, force: true, maxRetries: 0, retryDelay: 0 }) \dir -> do
          assertEqual "missing edition" false =<< liftEffect (alreadyPublished dir item [ reading ])
          liftEffect $ writeOutputs dir artifact
          assertEqual "matches" true =<< liftEffect (alreadyPublished dir item [ reading ])
          assertEqual "changed verse" false =<< liftEffect (alreadyPublished dir item [ reading { lines = [ "corrected verse" ] } ])
          assertEqual "changed source" false =<< liftEffect (alreadyPublished dir (item { guid = "different" }) [ reading ])
          liftEffect $ writeOutputs dir (artifact { llm = artifact.llm { calls = Array.take 2 calls } })
          assertEqual "missing call" false =<< liftEffect (alreadyPublished dir item [ reading ])
          liftEffect $ writeOutputs dir (artifact { commentary = commentary { excursus = "" } })
          assertEqual "empty commentary" false =<< liftEffect (alreadyPublished dir item [ reading ])
          liftEffect $ writeOutputs dir artifact
          liftEffect $ FS.unlink (dir <> "/d/" <> item.date <> "/index.html")
          assertEqual "missing page" false =<< liftEffect (alreadyPublished dir item [ reading ])

    test "selects the illuminated leaf from the season and feast, with no empty gloss" do
      art <- liftEffect $ readTextFile "public/illuminations.svg"
      for_ [ { date: "2026-01-04", emblem: "epiphany" }
           , { date: "2026-01-11", emblem: "baptism" }
           , { date: "2026-02-06", emblem: "ordinary" }
           , { date: "2026-02-18", emblem: "lent" }
           , { date: "2026-03-29", emblem: "holy-week" }
           , { date: "2026-04-02", emblem: "chalice" }
           , { date: "2026-04-03", emblem: "good-friday" }
           , { date: "2026-04-05", emblem: "easter" }
           , { date: "2026-05-14", emblem: "ascension" }
           , { date: "2026-05-24", emblem: "pentecost" }
           , { date: "2026-05-31", emblem: "trinity" }
           , { date: "2026-06-12", emblem: "heart" }
           , { date: "2026-08-15", emblem: "mary" }
           , { date: "2026-11-01", emblem: "saints" }
           , { date: "2026-12-22", emblem: "advent" }
           , { date: "2026-12-25", emblem: "christmas" }
           , { date: "2027-03-28", emblem: "easter" }
           ] \sample -> do
        observances <- liftEffect $ getObservances sample.date
        html <- liftEffect $ renderArtifactPage
          { assetPrefix: "../../", homeHref: "../../", archiveHref: "../../archive/", recentDates: [], permalinkHref: "./" }
          { date: sample.date, source: { guid: "", title: "", itemUrl: "", rssUrl: "" }
          , observances, readings: [], hoursOfPrayer: [], marginalia: [], commentary: emptyCommentary
          , llm: { generatedAt: "", calls: [] }
          }
        assertEqual sample.date true (contains (Pattern ("../../illuminations.svg#" <> sample.emblem <> "\"")) html)
        assertEqual sample.emblem true (contains (Pattern ("class=\"seal\" id=\"" <> sample.emblem <> "\"")) art)
        assertEqual "no blank commentary" false (contains (Pattern "commentary") html)

    test "rejects a publish target without a usable date or readings" do
      let item = { date: "2026-11-27", guid: "sample", title: "", pubDate: "", descriptionHtml: "", readings: [] }
      assertEqual "empty readings" (Left "No readings found for 2026-11-27") (selectFeedItem Nothing [ item ])
      assertEqual "missing date" (Left "Invalid date in RSS item sample") (selectFeedItem Nothing [ item { date = "" } ])

    test "resolves the Vatican December 12 comma citations without filling the gap" do
      let feed = parseWordOfDayFeed december12FeedXml
      item <- case selectFeedItem (Just "2026-12-12") feed.items of
        Left why -> throwError (error why)
        Right it -> pure it
      assertEqual "references" [ "Sirach 48:1-4,9-11", "Matthew 17:10-13" ]
        (map _.bibleApiReference item.readings)
      readings <- fetchReadings [] item
      assertEqual "verse groups" [ [ "1", "2", "3", "4", "9", "10", "11" ], [ "10", "11", "12", "13" ] ]
        (map _.lineRefs readings)
      assertEqual "missing Gospel" (Left "No Gospel found for 2026-12-12")
        (selectFeedItem Nothing [ item { readings = Array.take 1 item.readings } ])
      assertEqual "missing first reading" (Left "No first reading found for 2026-12-12")
        (selectFeedItem Nothing [ item { readings = Array.drop 1 item.readings } ])

    test "renders the two vetted DRA verse parts in the page and model input" do
      for_ [ { date: "2026-12-13", book: "Isaiah", citation: "61:1-2a, 10-11", comma: "61,1-2a.10-11"
             , reference: "Isaiah 61:1-2a,10-11", verse: "2a", keep: "acceptable year of the Lord.", omit: "day of vengeance" }
           , { date: "2026-12-14", book: "Numbers", citation: "24:2-7, 15-17a", comma: "24,2-7.15-17a"
             , reference: "Numbers 24:2-7,15-17a", verse: "17a", keep: "sceptre shall spring up from Israel.", omit: "chiefs of Moab" }
           ] \sample -> do
        for_ [ sample.citation, sample.comma ] \citation -> do
          let xml = "<rss><channel><item><guid>https://www.vaticannews.va/en/word-of-the-day/"
                    <> (if sample.date == "2026-12-13" then "2026/12/13" else "2026/12/14")
                    <> ".html</guid><description><![CDATA[<p>A reading from the Book of "
                    <> sample.book <> "<br />" <> citation <> "</p>"
                    <> "<p>From the Gospel according to John<br />1:6-8, 19-28</p>]]></description></item></channel></rss>"
          item <- case selectFeedItem (Just sample.date) (parseWordOfDayFeed xml).items of
            Left why -> throwError (error why)
            Right it -> pure it
          readings <- fetchReadings [] item
          assertEqual "source references" [ sample.reference, "John 1:6-8,19-28" ] (map _.reference readings)
          assertEqual "partial label" true (Array.any (Array.elem sample.verse <<< _.lineRefs) readings)
          let prompt = renderPromptInput readings
          assertEqual "prompt includes intended clause" true (contains (Pattern sample.keep) prompt)
          assertEqual "prompt excludes continuation" false (contains (Pattern sample.omit) prompt)
          observances <- liftEffect $ getObservances sample.date
          html <- liftEffect $ renderArtifactPage
            { assetPrefix: "../../", homeHref: "../../", archiveHref: "../../archive/", recentDates: [], permalinkHref: "./" }
            { date: sample.date, source: { guid: "", title: "", itemUrl: "", rssUrl: "" }
            , observances, readings, hoursOfPrayer: [], marginalia: [], commentary: emptyCommentary
            , llm: { generatedAt: "", calls: [] }
            }
          assertEqual "HTML includes intended clause" true (contains (Pattern sample.keep) html)
          assertEqual "HTML excludes continuation" false (contains (Pattern sample.omit) html)
      isaiah <- fetchBibleReading "Isaiah 61:2"
      numbers <- fetchBibleReading "Numbers 24:17"
      assertEqual "whole verses are unchanged" true
        (Array.any (contains (Pattern "day of vengeance")) isaiah.lines
          && Array.any (contains (Pattern "chiefs of Moab")) numbers.lines)

    test "parses 'and' as a verse separator" do
      reading <- fetchBibleReading "John 20:1 and 2-8"
      assertEqual "lineRefs" expectedJohn20 reading.lineRefs

    test "parses comma-separated verses" do
      reading <- fetchBibleReading "John 20:1, 2-8"
      assertEqual "lineRefs" expectedJohn20 reading.lineRefs

    test "parses comma-separated chapters" do
      reading <- fetchBibleReading "John 20:1,21:1-2"
      assertEqual "lineRefs" [ "20:1", "21:1", "21:2" ] reading.lineRefs

    test "keeps comma-separated cross-chapter citations separate" do
      reading <- fetchBibleReading "John 20:1,21:2"
      assertEqual "lineRefs" [ "20:1", "21:2" ] reading.lineRefs
      assertEqual "lines length" 2 (Array.length reading.lines)

    test "keeps semicolon-separated cross-chapter citations separate" do
      reading <- fetchBibleReading "John 20:1;21:2"
      assertEqual "lineRefs" [ "20:1", "21:2" ] reading.lineRefs
      assertEqual "lines length" 2 (Array.length reading.lines)

    test "parses ordinal book references" do
      reading <- fetchBibleReading "1 John 1:1-4"
      assertEqual "lineRefs" [ "1", "2", "3", "4" ] reading.lineRefs

    test "reads verse-only citations in single-chapter books" do
      let cases =
            [ { heading: "A reading from the Third Letter of John", book: "3 John" }
            , { heading: "A reading from the Second Letter of John", book: "2 John" }
            , { heading: "A reading from the Letter to Philemon", book: "Philemon" }
            , { heading: "A reading from the Letter of Jude", book: "Jude" }
            , { heading: "A reading from the Book of Obadiah", book: "Obadiah" }
            ]
      cases # traverse_ \c -> do
        let feed = parseWordOfDayFeed (verseOnlyFeedXml c.heading "5-8")
        item <- case Array.head feed.items of
          Nothing -> throwError (error "expected one feed item")
          Just it -> pure it
        assertEqual "references"
          [ c.book <> " 1:5-8", "Luke 18:1-8" ]
          (item.readings <#> _.bibleApiReference)
        reading <- fetchBibleReading (c.book <> " 1:5-8")
        assertEqual "lineRefs" [ "5", "6", "7", "8" ] reading.lineRefs

    test "does not treat commentary as a reading or assume omitted chapters in other books" do
      let feed = parseWordOfDayFeed (verseOnlyFeedXml "A reading from the First Letter of John" "5-8")
      item <- case Array.head feed.items of
        Nothing -> throwError (error "expected one feed item")
        Just it -> pure it
      assertEqual "only the gospel" [ "Luke 18:1-8" ] (item.readings <#> _.bibleApiReference)

    test "resolves the Advent Isaiah lectionary citation to the correct Douay-Rheims verses" do
      [ "63:16b-17, 19b; 64:2-7", "63:16B–17, 19B, 64:2–7" ] # traverse_ \citation -> do
        let feed = parseWordOfDayFeed (isaiahFeedXml citation)
        item <- case Array.head feed.items of
          Nothing -> throwError (error "expected one feed item")
          Just it -> pure it
        readings <- fetchReadings [] item
        first <- case Array.head readings of
          Nothing -> throwError (error "expected a first reading")
          Just r -> pure r
        assertEqual "resolved reference" "Isaiah 63:16-17,64:1,3-8" first.reference
        assertEqual "lineRefs"
          [ "63:16", "63:17", "64:1", "64:3", "64:4", "64:5", "64:6", "64:7", "64:8" ]
          first.lineRefs
        assertEqual "heavens opening" (Just true) (contains (Pattern "rend the heavens") <$> Array.index first.lines 2)
        assertEqual "clay and maker" (Just true) (contains (Pattern "we are clay: and thou art our maker") <$> Array.last first.lines)
        let sourceRef = (Array.head item.readings) <#> _.bibleApiReference
        from <- case sourceRef of
          Nothing -> throwError (error "expected a source citation")
          Just ref -> pure ref
        manual <- fetchReadings [ { from, to: "Isaiah 63:19" } ] item
        assertEqual "manual override takes precedence" (Just "Isaiah 63:19") (_.reference <$> Array.head manual)
        unchanged <- fetchReadings [ { from, to: from } ] item
        assertEqual "explicit no-op override takes precedence" (Just from) (_.reference <$> Array.head unchanged)
        assertEqual "Gospel unchanged" (Just "Mark 13:33-37") (_.reference <$> Array.last readings)

    test "does not remap nearby Isaiah readings, direct references, or the chapter 8 fold" do
      [ { citation: "63:16b-17, 19; 64:2-7", expected: "Isaiah 63:16-17,19; 64:2-7" }
      , { citation: "63:19b", expected: "Isaiah 63:19" }
      , { citation: "64:2-7", expected: "Isaiah 64:2-7" }
      ] # traverse_ \c -> do
        let feed = parseWordOfDayFeed (isaiahFeedXml c.citation)
        item <- case Array.head feed.items of
          Nothing -> throwError (error "expected one feed item")
          Just it -> pure it
        readings <- fetchReadings [] item
        assertEqual "nearby reference" (Just c.expected) (_.reference <$> Array.head readings)
      direct <- fetchBibleReading "Isaiah 63:19"
      assertEqual "direct DRA text" (Just true) (contains (Pattern "We are become as in the beginning") <$> Array.head direct.lines)
      folded <- fetchBibleReading "Isaiah 8:23"
      original <- fetchBibleReading "Isaiah 9:1"
      assertEqual "Isaiah 8 fold text" original.lines folded.lines

    test "resolves book aliases" do
      reading <- fetchBibleReading "Ecclesiasticus 3:2-3"
      assertEqual "reference" "Sirach 3:2-3" reading.reference
      assertEqual "lineRefs" [ "2", "3" ] reading.lineRefs
      songs <- fetchBibleReading "Songs 3:1-4"
      assertEqual "reference" "Song of Songs 3:1-4" songs.reference
      assertEqual "lineRefs" [ "1", "2", "3", "4" ] songs.lineRefs

    test "resolves book abbreviations" do
      reading <- fetchBibleReading "Jn 3:16"
      assertEqual "reference" "John 3:16" reading.reference
      assertEqual "lineRefs" [ "16" ] reading.lineRefs

    test "tolerates null verses in data" do
      -- Vulgate psalm 115 begins at verse 10 (it is the tail of Hebrew psalm
      -- 116), so 115:1 has no text by design rather than by extraction damage.
      reading <- fetchBibleReading "Psalms 115:1"
      assertEqual "lineRefs" [ "1" ] reading.lineRefs
      assertEqual "lines length" 1 (Array.length reading.lines)

    test "parses en-dash in same-chapter range" do
      reading <- fetchBibleReading "John 20:1–8"
      assertEqual "lineRefs" expectedJohn20 reading.lineRefs

    test "parses cross-chapter range with en-dash" do
      reading <- fetchBibleReading "1 John 2:29–3:6"
      assertEqual "lineRefs" [ "2:29", "3:1", "3:2", "3:3", "3:4", "3:5", "3:6" ] reading.lineRefs
      assertEqual "lines length" 7 (Array.length reading.lines)

    test "repairs an upstream-mangled cross-chapter dash from the feed" do
      let feed = parseWordOfDayFeed mangledDashFeedXml
      item <- case Array.head feed.items of
        Nothing -> throwError (error "expected one feed item")
        Just it -> pure it
      first <- case Array.find (\r -> r.kind == "first") item.readings of
        Nothing -> throwError (error "expected a first reading")
        Just r -> pure r
      assertEqual "first reference" "Habakkuk 1:12-2:4" first.bibleApiReference
      -- An untouched ASCII citation in the same item must survive unchanged.
      gospel <- case Array.find (\r -> r.kind == "gospel") item.readings of
        Nothing -> throwError (error "expected a gospel reading")
        Just r -> pure r
      assertEqual "gospel reference" "Matthew 17:14-20" gospel.bibleApiReference
      reading <- fetchBibleReading first.bibleApiReference
      assertEqual "lineRefs" expectedHabakkuk reading.lineRefs
      assertEqual "lines length" 10 (Array.length reading.lines)

    test "drops multi-letter and upper-case verse-part markers" do
      -- Reaches the parser directly, bypassing the RSS normaliser, so the
      -- citation grammar has to handle the markers on its own.
      reading <- fetchBibleReading "Revelation 11:19A; 12:1-6A, 10AB"
      assertEqual "lineRefs" expectedRevelation reading.lineRefs
      assertEqual "lines length" 8 (Array.length reading.lines)
      lower <- fetchBibleReading "Revelation 11:19a; 12:1-6a, 10ab"
      assertEqual "case agnostic" reading.lineRefs lower.lineRefs

    test "strips verse-part markers from a feed citation" do
      let feed = parseWordOfDayFeed versePartFeedXml
      item <- case Array.head feed.items of
        Nothing -> throwError (error "expected one feed item")
        Just it -> pure it
      first <- case Array.find (\r -> r.kind == "first") item.readings of
        Nothing -> throwError (error "expected a first reading")
        Just r -> pure r
      assertEqual "first reference" "Revelation 11:19; 12:1-6,10" first.bibleApiReference
      reading <- fetchBibleReading first.bibleApiReference
      assertEqual "lineRefs" expectedRevelation reading.lineRefs

    test "repairs upstream heading typos before selecting the first reading" do
      let feed = parseWordOfDayFeed headingTypoFeedXml
      item <- case Array.head feed.items of
        Nothing -> throwError (error "expected one feed item")
        Just it -> pure it
      assertEqual "selected readings" 2 (Array.length item.readings)
      first <- case Array.find (\r -> r.kind == "first") item.readings of
        Nothing -> throwError (error "expected a first reading")
        Just r -> pure r
      assertEqual "first reference" "Sirach 27:30—28:7" first.bibleApiReference
      gospel <- case Array.find (\r -> r.kind == "gospel") item.readings of
        Nothing -> throwError (error "expected a gospel reading")
        Just r -> pure r
      assertEqual "gospel reference" "Matthew 18:21-35" gospel.bibleApiReference

    test "repairs glued theRomans headings" do
      let feed = parseWordOfDayFeed gluedRomansFeedXml
      item <- case Array.head feed.items of
        Nothing -> throwError (error "expected one feed item")
        Just it -> pure it
      first <- case Array.find (\r -> r.kind == "first") item.readings of
        Nothing -> throwError (error "expected a first reading")
        Just r -> pure r
      assertEqual "first reference" "Romans 14:7-9" first.bibleApiReference
      reading <- fetchBibleReading first.bibleApiReference
      assertEqual "lineRefs" [ "7", "8", "9" ] reading.lineRefs

    test "collapses verses the Vulgate merged into a single DRA verse" do
      -- DRA Amos 9:14 carries both modern 9:14 and 9:15. The shared text must
      -- be emitted once under a spanning label, not repeated once per verse.
      reading <- fetchBibleReading "Amos 9:11-15"
      assertEqual "lineRefs" [ "11", "12", "13", "14-15" ] reading.lineRefs
      assertEqual "no verse text repeated"
        (Array.length reading.lines)
        (Array.length (Array.nub reading.lines))
      -- Mark 4:40 likewise absorbs modern 4:41; this is a common Sunday gospel.
      storm <- fetchBibleReading "Mark 4:35-41"
      assertEqual "Mark lineRefs" [ "35", "36", "37", "38", "39", "40-41" ] storm.lineRefs
      -- A citation naming only the absorbed verse still resolves on its own.
      lone <- fetchBibleReading "Amos 9:15"
      assertEqual "lone collapsed verse" [ "15" ] lone.lineRefs

    test "resolves Job 42:17, which DRA merges into 42:16" do
      -- The lectionary cites Job 42:1-3,5-6,12-17, but DRA Job 42 ends at verse
      -- 16, which carries the death notice of modern 42:17.
      reading <- fetchBibleReading "Job 42:1-3,5-6,12-17"
      assertEqual "lineRefs"
        [ "1", "2", "3", "5", "6", "12", "13", "14", "15", "16-17" ]
        reading.lineRefs
      assertEqual "merged verse text"
        (Just "And Job lived after these things, a hundred and forty years, and he saw his children, and his children's children, unto the fourth generation, and he died an old man, and full of days.")
        (Array.last reading.lines)

    test "maps 2 Thessalonians 2 across the dropped verse marker" do
      reading <- fetchBibleReading "2 Thessalonians 2:1-3,14-17"
      assertEqual "lineRefs" [ "1", "2", "3", "14", "15", "16", "17" ] reading.lineRefs
      assertEqual "lines length" 7 (Array.length reading.lines)
      -- Modern 2:17 is DRA 2:16. Asserting the text, not just that something
      -- resolved: an off-by-one in the offset would quietly serve 2:16 instead.
      assertEqual "text of modern 2:17"
        (Just "Exhort your hearts and confirm you in every good work and word.")
        (Array.last reading.lines)
      -- Verses before the drop are untouched.
      early <- fetchBibleReading "2 Thessalonians 2:5"
      assertEqual "text of modern 2:5"
        (Just "Remember you not that, when I was yet with you, I told you these things?")
        (Array.head early.lines)

    test "verse text carries no editorial footnote" do
      -- The source prints Challoner's notes as their own blocks. They are
      -- commentary, not scripture, and must never reach a reading.
      reading <- fetchBibleReading "Genesis 1:6"
      assertEqual "Genesis 1:6"
        (Just "And God said: Let there be a firmament made amidst the waters: and let it divide the waters from the waters.")
        (Array.head reading.lines)

    test "recovers verses the source marks irregularly" do
      -- "1:18:" uses a colon instead of a full stop.
      colonMarker <- fetchBibleReading "Exodus 1:18"
      assertEqual "Exodus 1:18"
        (Just "And the king called for them and said: What is it that you meant to do, that you would save the men children?")
        (Array.head colonMarker.lines)
      -- "1:16" carries no punctuation after the verse number at all.
      bareMarker <- fetchBibleReading "Joel 1:16"
      assertEqual "Joel 1:16"
        (Just "Is not your food cut off before your eyes, joy and gladness from the house of our God?")
        (Array.head bareMarker.lines)
      -- "4:32" is run together with 4:31 inside a single block.
      inlineMarker <- fetchBibleReading "1 Maccabees 4:32"
      assertEqual "1 Maccabees 4:32"
        (Just "Strike them with fear, and cause the boldness of their strength to languish, and let them quake at their own destruction.")
        (Array.head inlineMarker.lines)

    test "keeps chapters aligned when a heading is irregular" do
      -- "Job Chapter 39" runs into its summary on one line, and
      -- "1 Machabees Chapter 2." carries a trailing full stop. Missing either
      -- heading silently overwrites the preceding chapter.
      job <- fetchBibleReading "Job 38:1"
      assertEqual "Job 38:1"
        (Just "Then the Lord answered Job out of a whirlwind, and said:")
        (Array.head job.lines)
      maccabees <- fetchBibleReading "1 Maccabees 1:1"
      assertEqual "1 Maccabees 1:1"
        (Just "Now it came to pass, after that Alexander the son of Philip the Macedonian, who first reigned in Greece, coming out of the land of Cethim, had overthrown Darius, king of the Persians and Medes:")
        (Array.head maccabees.lines)

    test "continues Vulgate psalm 9 past the Hebrew divider" do
      -- The source restarts numbering at 1 after the divider, but those verses
      -- are psalm 9:22-39, not a second psalm 9.
      reading <- fetchBibleReading "Psalms 9:22"
      assertEqual "Psalms 9:22"
        (Just "Why, O Lord, hast thou retired afar off? why dost thou slight us in our wants, in the time of trouble?")
        (Array.head reading.lines)
      whole <- fetchBibleReading "Psalms 9:1-39"
      assertEqual "psalm 9 length" 39 (Array.length whole.lines)

    liftEffect (log "All tests passed.")

test :: String -> Aff Unit -> Aff Unit
test label action = do
  result <- attempt action
  case result of
    Left err -> throwError (error (label <> " failed: " <> show err))
    Right _ -> liftEffect (log ("ok " <> label))

assertEqual :: forall a. Eq a => Show a => String -> a -> a -> Aff Unit
assertEqual label expected actual =
  if expected == actual then
    pure unit
  else
    throwError
      (error (label <> " expected " <> show expected <> " but got " <> show actual))

expectedJohn20 :: Array String
expectedJohn20 =
  [ "1"
  , "2"
  , "3"
  , "4"
  , "5"
  , "6"
  , "7"
  , "8"
  ]

expectedHabakkuk :: Array String
expectedHabakkuk =
  [ "1:12"
  , "1:13"
  , "1:14"
  , "1:15"
  , "1:16"
  , "1:17"
  , "2:1"
  , "2:2"
  , "2:3"
  , "2:4"
  ]

expectedRevelation :: Array String
expectedRevelation =
  [ "11:19"
  , "12:1"
  , "12:2"
  , "12:3"
  , "12:4"
  , "12:5"
  , "12:6"
  , "12:10"
  ]

-- | Synthetic fixture based on the published November 29 lectionary citation.
isaiahFeedXml :: String -> String
isaiahFeedXml citation =
  """<rss><channel><item>
<guid>https://www.vaticannews.va/en/word-of-the-day/2026/11/29.html</guid>
<description><![CDATA[<p>A reading from the Book of Isaiah<br /> """ <> citation <> """</p>
<p>From the Gospel according to Mark<br /> 13:33-37</p>
]]></description></item></channel></rss>"""

-- | The 2026-11-14 item omits the chapter for 3 John and includes an inline
-- | citation in the commentary, which previously became a bogus first reading.
verseOnlyFeedXml :: String -> String -> String
verseOnlyFeedXml heading citation =
  """<rss><channel><item>
<title>Gospel and Word of the Day - 14 November 2026</title>
<guid>https://www.vaticannews.va/en/word-of-the-day/2026/11/14.html</guid>
<description><![CDATA[<p>""" <> heading <> "<br /> " <> citation <> """</p>
<p>Beloved, you are faithful in all you do for the brothers and sisters.</p>
<p>From the Gospel according to Luke<br /> 18:1-8</p>
<p>Jesus told his disciples a parable.</p>
<p>Christ speaks to his disciples of the “need to pray always, and not to lose heart” (Lk 18:1). Just as we never grow weary of breathing, so let us never grow weary of praying!</p>
]]></description></item></channel></rss>"""

-- | Trimmed copy of the 2026-08-08 Vatican News item that broke the nightly
-- | run: upstream flattened every non-ASCII character to '?', so the
-- | cross-chapter dash in "1:12-2:4" and the opening quote in the Gospel prose
-- | both arrive as '?'. Only the former may be repaired.
mangledDashFeedXml :: String
mangledDashFeedXml =
  """<?xml version="1.0" encoding="UTF-8"?>
<rss version="2.0">
  <channel>
    <title>Word of the day</title>
    <link>https://www.vaticannews.va/en/word-of-the-day.html</link>
    <item>
      <title>Gospel and Word of the Day - 08 August 2026</title>
      <guid>https://www.vaticannews.va/en/word-of-the-day/2026/08/08.html</guid>
      <pubDate>Sat, 08 Aug 2026 00:00:00 +0200</pubDate>
      <description><![CDATA[<p>A reading from the Book of&nbsp;Habakkuk<br /> 1:12?2:4</p>
<p>Are you not from eternity, O LORD,<br /> my holy God, immortal?</p>
<p>From the Gospel according to Matthew<br /> 17:14-20</p>
<p>A man came up to Jesus, knelt down before him, and said,<br /> ?Lord, have pity on my son.</p>]]></description>
    </item>
  </channel>
</rss>"""

-- | Trimmed copy of the 2026-08-15 Vatican News item (the Assumption) that
-- | broke the nightly run: the lectionary cites parts of verses, and upstream
-- | upper-cases the part markers -- "11:19A; 12:1-6A, 10AB". "10AB" is the
-- | awkward one, being a two-letter marker.
versePartFeedXml :: String
versePartFeedXml =
  """<?xml version="1.0" encoding="UTF-8"?>
<rss version="2.0">
  <channel>
    <title>Word of the day</title>
    <link>https://www.vaticannews.va/en/word-of-the-day.html</link>
    <item>
      <title>Gospel and Word of the Day - 15 August 2026</title>
      <guid>https://www.vaticannews.va/en/word-of-the-day/2026/08/15.html</guid>
      <pubDate>Sat, 15 Aug 2026 00:00:00 +0200</pubDate>
      <description><![CDATA[<p>A reading from the Book of Revelation<br /> 11:19A; 12:1-6A, 10AB</p>
<p>God?s temple in heaven was opened.</p>
<p>From the Gospel according to Luke<br /> 1:39-56</p>
<p>Mary set out and travelled to the hill country in haste.</p>]]></description>
    </item>
  </channel>
</rss>"""

-- | Trimmed copy of the 2026-09-13 item: upstream typed "Book ok Sirach",
-- | which must still select Sirach as the first reading instead of falling
-- | through to the extra Sunday epistle.
headingTypoFeedXml :: String
headingTypoFeedXml =
  """<?xml version="1.0" encoding="UTF-8"?>
<rss version="2.0">
  <channel>
    <title>Word of the day</title>
    <link>https://www.vaticannews.va/en/word-of-the-day.html</link>
    <item>
      <title>Gospel and Word of the Day - 13 September 2026</title>
      <guid>https://www.vaticannews.va/en/word-of-the-day/2026/09/13.html</guid>
      <pubDate>Sun, 13 Sep 2026 00:00:00 +0200</pubDate>
      <description><![CDATA[<p>A reading from the Book ok Sirach<br /> 27:30—28:7</p>
<p>A reading from the Letter to theRomans<br /> 14:7-9</p>
<p>From the Gospel according to Matthew<br /> 18:21-35</p>]]></description>
    </item>
  </channel>
</rss>"""

-- | Same upstream typo isolated so the glued book token remains covered even
-- | when there is no prior first reading to hide it.
gluedRomansFeedXml :: String
gluedRomansFeedXml =
  """<?xml version="1.0" encoding="UTF-8"?>
<rss version="2.0">
  <channel>
    <title>Word of the day</title>
    <link>https://www.vaticannews.va/en/word-of-the-day.html</link>
    <item>
      <title>Gospel and Word of the Day - 13 September 2026</title>
      <guid>https://www.vaticannews.va/en/word-of-the-day/2026/09/13.html</guid>
      <pubDate>Sun, 13 Sep 2026 00:00:00 +0200</pubDate>
      <description><![CDATA[<p>A reading from the Letter to theRomans<br /> 14:7-9</p>
<p>From the Gospel according to Matthew<br /> 18:21-35</p>]]></description>
    </item>
  </channel>
</rss>"""

-- | Reading headings and citations from the December 12, 2026 RSS item.
december12FeedXml :: String
december12FeedXml =
  """<rss><channel><item>
<guid>https://www.vaticannews.va/en/word-of-the-day/2026/12/12.html</guid>
<description><![CDATA[
<p>A reading from the Book of Sirach<br /> <i>Sir 48,1-4.9-11&nbsp;</i></p>
<p>From the Gospel according to Mattew<br /> 17,10-13</p>
<p>Commentary about Elijah [cf. Mt 17:3].</p>
]]></description></item></channel></rss>"""
