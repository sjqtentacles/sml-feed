(* Tests for sml-feed: RSS 2.0 + Atom 1.0 parsing, generation, RFC date
   handling, cross-format conversion, and round-trips. Vectors are real RSS /
   Atom documents with RFC-822 (RSS) and RFC-3339 (Atom) dates. *)

structure Tests =
struct
  open Harness
  structure F = Feed

  (* ---- canonical vectors ------------------------------------------------- *)

  val rssDoc =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n\
    \<rss version=\"2.0\">\n\
    \  <channel>\n\
    \    <title>Example Feed</title>\n\
    \    <link>http://example.org/</link>\n\
    \    <description>A sample feed</description>\n\
    \    <lastBuildDate>Mon, 06 Sep 2021 16:45:00 GMT</lastBuildDate>\n\
    \    <item>\n\
    \      <title>First post</title>\n\
    \      <link>http://example.org/1</link>\n\
    \      <description>The first item</description>\n\
    \      <pubDate>Mon, 06 Sep 2021 16:45:00 GMT</pubDate>\n\
    \      <guid>http://example.org/1</guid>\n\
    \    </item>\n\
    \    <item>\n\
    \      <title>Second post</title>\n\
    \      <link>http://example.org/2</link>\n\
    \      <description>The second item</description>\n\
    \      <pubDate>Tue, 07 Sep 2021 09:30:00 GMT</pubDate>\n\
    \      <guid>http://example.org/2</guid>\n\
    \    </item>\n\
    \  </channel>\n\
    \</rss>\n"

  val atomDoc =
    "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n\
    \<feed xmlns=\"http://www.w3.org/2005/Atom\">\n\
    \  <title>Example Feed</title>\n\
    \  <id>urn:example:feed</id>\n\
    \  <updated>2021-09-06T16:45:00Z</updated>\n\
    \  <link href=\"http://example.org/\"/>\n\
    \  <entry>\n\
    \    <title>First post</title>\n\
    \    <id>urn:example:1</id>\n\
    \    <updated>2021-09-06T16:45:00Z</updated>\n\
    \    <summary>The first item</summary>\n\
    \  </entry>\n\
    \  <entry>\n\
    \    <title>Second post</title>\n\
    \    <id>urn:example:2</id>\n\
    \    <updated>2021-09-07T09:30:00Z</updated>\n\
    \    <summary>The second item</summary>\n\
    \  </entry>\n\
    \</feed>\n"

  fun dt (y, mo, d, h, mi, s) : F.datetime =
    { date = { year = y, month = mo, day = d }
    , time = { hour = h, minute = mi, second = s, nano = 0 } }

  val d1 = dt (2021, 9, 6, 16, 45, 0)
  val d2 = dt (2021, 9, 7, 9, 30, 0)

  fun runAll () =
    let
      (* ---- RFC date helpers -------------------------------------------- *)
      val () = section "RFC-822 dates (RSS pubDate)"
      val () = checkString "format RFC-822"
                 ("Mon, 06 Sep 2021 16:45:00 GMT", F.formatRfc822 d1)
      val () = checkString "format RFC-822 (Tue)"
                 ("Tue, 07 Sep 2021 09:30:00 GMT", F.formatRfc822 d2)
      val () = checkBool "parse RFC-822 round-trips"
                 (true, F.parseRfc822 "Mon, 06 Sep 2021 16:45:00 GMT" = SOME d1)
      val () = checkBool "parse RFC-822 without day name"
                 (true, F.parseRfc822 "06 Sep 2021 16:45:00 GMT" = SOME d1)
      val () = checkBool "parse RFC-822 numeric offset +0000"
                 (true, F.parseRfc822 "Mon, 06 Sep 2021 16:45:00 +0000" = SOME d1)
      val () = checkBool "parse RFC-822 garbage -> NONE"
                 (true, F.parseRfc822 "not a date" = NONE)

      val () = section "RFC-3339 dates (Atom)"
      val () = checkString "format RFC-3339"
                 ("2021-09-06T16:45:00Z", F.formatRfc3339 d1)
      val () = checkBool "parse RFC-3339 round-trips"
                 (true, F.parseRfc3339 "2021-09-06T16:45:00Z" = SOME d1)

      (* ---- malformed / hostile date input (must never raise) ----------- *)
      (* On MLton the default int is 32-bit, so an unchecked Int.fromString on
         a digit string past 2^31 RAISES Overflow (Poly/ML silently succeeds).
         A truncated timezone/date string can drive an unguarded substring off
         the end and RAISE Subscript. The parser's documented failure path for
         a bad date is NONE; it must reach it WITHOUT ever raising, identically
         on both compilers. Each check runs the parser inside checkRaises-free
         code and asserts it neither raised nor produced a spurious SOME. *)
      fun parses822NoRaise s =
        (F.parseRfc822 s; true) handle _ => false
      val () = section "malformed dates never raise (bounded fields)"
      (* (a) year past 2^31 -> NONE, no Overflow *)
      val () = checkBool "huge year does not raise"
                 (true, parses822NoRaise "Mon, 06 Sep 9999999999 16:45:00 GMT")
      val () = checkBool "huge year -> NONE"
                 (true, F.parseRfc822 "Mon, 06 Sep 9999999999 16:45:00 GMT" = NONE)
      (* out-of-range hour/second digits also over 2^31 *)
      val () = checkBool "huge time field does not raise"
                 (true, parses822NoRaise "Mon, 06 Sep 2021 99999999999:45:00 GMT")
      (* numeric tz offset with a digit run past 2^31 *)
      val () = checkBool "huge tz offset does not raise"
                 (true, parses822NoRaise "Mon, 06 Sep 2021 16:45:00 +9999999999")
      (* (b) truncated / short timezone -> NONE, no Subscript *)
      val () = checkBool "truncated tz does not raise"
                 (true, parses822NoRaise "Mon, 06 Sep 2021 16:45:00 +01")
      val () = checkBool "truncated tz -> NONE"
                 (true, F.parseRfc822 "Mon, 06 Sep 2021 16:45:00 +01" = NONE)
      val () = checkBool "one-char tz does not raise"
                 (true, parses822NoRaise "Mon, 06 Sep 2021 16:45:00 +")
      (* a normal, valid RFC-822 date still parses correctly *)
      val () = checkBool "valid date still parses after guards"
                 (true, F.parseRfc822 "Mon, 06 Sep 2021 16:45:00 GMT" = SOME d1)
      val () = checkBool "valid numeric-offset date still parses"
                 (true, F.parseRfc822 "Mon, 06 Sep 2021 16:45:00 +0000" = SOME d1)

      (* `safe` turns an escaping exception into a failed check *)
      fun safe f = f () handle _ => false
      fun is822 (s, want) = safe (fn () => F.parseRfc822 s = want)
      fun is3339 (s, want) = safe (fn () => F.parseRfc3339 s = want)
      val () = section "RFC-822 fields are validated"
      val () = List.app (fn s => check ("NONE: " ^ s) (is822 (s, NONE)))
                 [ "99 Jan 2021 25:61:61 GMT"
                 , "31 Feb 2021 10:00:00 +0100"
                 , "31 Feb 2021 10:00:00 GMT"
                 , "00 Jan 2021 10:00:00 GMT"
                 , "06 Sep 2021 24:00:00 GMT"
                 , "06 Sep 2021 16:60:00 GMT"
                 , "06 Sep 2021 16:45:61 GMT"
                 , "06 Sep 2021 16:45:00 +2400"
                 , "06 Sep 2021 16:45:00 +0160"
                 , "06 Sep 2021 16:45:00 +-1-1"
                 , "6th Sep 2021x 16:45:00 GMT"
                 , "06 Sep -021 16:45:00 GMT"
                 , "06 Sep 1 16:45:00 GMT"
                 , "06 Sep 2021 16 GMT" ]
      val () = check "29 Feb in a leap year"
                 (is822 ("29 Feb 2020 23:59:59 GMT", SOME (dt (2020, 2, 29, 23, 59, 59))))
      val () = check "offset +2359"
                 (is822 ("07 Sep 2021 16:44:00 +2359", SOME d1))
      val () = check "offset -0530 crosses midnight"
                 (is822 ("06 Sep 2021 23:00:00 -0530", SOME (dt (2021, 9, 7, 4, 30, 0))))

      val () = check "leap second"
                 (is822 ("Sat, 31 Dec 2016 23:59:60 GMT", SOME (dt (2016, 12, 31, 23, 59, 60))))
      val () = check "leap second with an offset"
                 (is822 ("31 Dec 2016 18:59:60 -0500", SOME (dt (2016, 12, 31, 23, 59, 60))))
      val () = check "leap second on an impossible date"
                 (is822 ("31 Feb 2016 23:59:60 GMT", NONE))
      val () = checkString "leap second formats back"
                 ("Sat, 31 Dec 2016 23:59:60 GMT",
                  F.formatRfc822 (dt (2016, 12, 31, 23, 59, 60)))

      val () = section "years are limited to 0-9999"
      val () = check "RFC-822 year 6000000 with offset"
                 (is822 ("06 Sep 6000000 16:45:00 +0100", NONE))
      val () = check "RFC-822 year 6000000 GMT"
                 (is822 ("06 Sep 6000000 16:45:00 GMT", NONE))
      val () = check "RFC-822 year 10000" (is822 ("06 Sep 10000 16:45:00 GMT", NONE))
      val () = check "RFC-822 year 9999"
                 (is822 ("31 Dec 9999 23:59:59 GMT", SOME (dt (9999, 12, 31, 23, 59, 59))))
      val () = check "RFC-822 offset leaving year 9999"
                 (is822 ("31 Dec 9999 23:59:59 -0100", NONE))
      val () = check "RFC-3339 year 6000000"
                 (is3339 ("6000000-09-06T16:45:00Z", NONE))
      val () = check "RFC-3339 year 10000" (is3339 ("10000-01-01T00:00:00Z", NONE))
      val () = check "RFC-3339 year 9999"
                 (is3339 ("9999-12-31T23:59:59Z", SOME (dt (9999, 12, 31, 23, 59, 59))))
      val () = check "RFC-3339 offset"
                 (is3339 ("2021-09-06T17:45:00+01:00", SOME d1))
      val () = check "RFC-3339 garbage" (is3339 ("not a date", NONE))

      val () = section "RFC-822 zones, short years, optional seconds"
      val () = List.app (fn (z, h) =>
                   check z (is822 ("Mon, 06 Sep 2021 " ^ h ^ ":45:00 " ^ z, SOME d1)))
                 [ ("EST", "11"), ("EDT", "12"), ("CST", "10"), ("CDT", "11")
                 , ("MST", "09"), ("MDT", "10"), ("PST", "08"), ("PDT", "09")
                 , ("UT", "16"), ("Z", "16"), ("gmt", "16"), ("est", "11") ]
      val () = check "EST crosses midnight"
                 (is822 ("06 Sep 2021 20:00:00 EST", SOME (dt (2021, 9, 7, 1, 0, 0))))
      val () = check "unknown zone" (is822 ("06 Sep 2021 16:45:00 XYZ", NONE))
      val () = check "no seconds" (is822 ("Mon, 06 Sep 2021 16:45 GMT", SOME d1))
      val () = check "month in upper case" (is822 ("06 SEP 2021 16:45:00 GMT", SOME d1))
      val () = List.app (fn (y, want) =>
                   check ("year " ^ y)
                     (is822 ("06 Sep " ^ y ^ " 16:45:00 GMT", SOME (dt (want, 9, 6, 16, 45, 0)))))
                 [ ("21", 2021), ("00", 2000), ("49", 2049), ("50", 1950), ("99", 1999)
                 , ("121", 2021), ("0021", 21) ]
      val () = checkBool "a year below 1000 round-trips"
                 (true, F.parseRfc822 (F.formatRfc822 (dt (21, 9, 6, 16, 45, 0)))
                        = SOME (dt (21, 9, 6, 16, 45, 0)))

      (* ---- extension elements, link choice, BOM, xhtml ------------------ *)
      val wordpress =
        "<rss version=\"2.0\" xmlns:atom=\"http://www.w3.org/2005/Atom\" \
        \xmlns:itunes=\"http://www.itunes.com/dtds/podcast-1.0.dtd\"><channel>\
        \<title>T</title>\
        \<atom:link href=\"http://example.org/feed\" rel=\"self\"/>\
        \<link>http://example.org/</link>\
        \<item><itunes:title>Long</itunes:title><title>Short</title>\
        \<itunes:author>Pod</itunes:author></item>\
        \</channel></rss>"
      val wp = F.parseRss wordpress
      val () = section "extension elements do not shadow core ones"
      val () = checkString "channel link after atom:link" ("http://example.org/", #link wp)
      val () = checkString "item title after itunes:title"
                 ("Short", #title (List.hd (#items wp)))
      val () = checkBool "itunes:author is not author"
                 (true, #author (List.hd (#items wp)) = NONE)
      val () = checkString "RSS in a default namespace still parses"
                 ("T", #title (F.parseRss
                    "<rss xmlns=\"urn:x\"><channel><title>T</title></channel></rss>"))
      val () = check "default namespace declared on <channel>"
                 (safe (fn () =>
                    let val f = F.parse "<rss><channel xmlns='http://x'><title>t</title>\
                                        \<item><title>i</title></item></channel></rss>"
                    in #title f = "t" andalso List.map #title (#items f) = ["i"] end))
      val () = checkString "prefixed Atom still parses"
                 ("T", #title (F.parseAtom
                    "<a:feed xmlns:a=\"http://www.w3.org/2005/Atom\"><a:title>T</a:title></a:feed>"))

      fun atomWith body =
        F.parseAtom ("<feed xmlns=\"http://www.w3.org/2005/Atom\">" ^ body ^ "</feed>")
      fun atomLink body = #link (atomWith body)
      val self = "<link rel=\"self\" href=\"http://example.org/feed.atom\"/>"
      val () = section "Atom link prefers rel=alternate"
      val () = checkString "link without rel after self"
                 ("http://example.org/", atomLink (self ^ "<link href=\"http://example.org/\"/>"))
      val () = checkString "rel=alternate after self"
                 ("http://example.org/",
                  atomLink (self ^ "<link rel=\"alternate\" href=\"http://example.org/\"/>"))
      val () = checkString "only a self link"
                 ("http://example.org/feed.atom", atomLink self)
      val () = checkString "entry link after an enclosure"
                 ("http://example.org/1",
                  #link (List.hd (#items (atomWith
                    "<entry><link rel=\"enclosure\" href=\"http://example.org/1.mp3\"/>\
                    \<link href=\"http://example.org/1\"/></entry>"))))

      val () = section "UTF-8 byte order mark is skipped"
      val () = checkBool "RSS"
                 (true, safe (fn () => F.parse ("\239\187\191" ^ rssDoc) = F.parse rssDoc))
      val () = checkBool "Atom"
                 (true, safe (fn () => F.parse ("\239\187\191" ^ atomDoc) = F.parse atomDoc))

      val () = section "Atom type=xhtml keeps its markup"
      val xh = List.hd (#items (atomWith
                 "<entry><title type=\"xhtml\"><div xmlns=\"http://www.w3.org/1999/xhtml\">\
                 \A <i>b</i></div></title>\
                 \<summary type=\"text\">x &amp; y</summary>\
                 \<content type=\"xhtml\"><div xmlns=\"http://www.w3.org/1999/xhtml\">\
                 \<p>Hi <b>there</b> &amp; you</p></div></content></entry>"))
      val () = checkBool "content"
                 (true, #content xh = SOME "<p>Hi <b>there</b> &amp; you</p>")
      val () = checkString "title" ("A <i>b</i>", #title xh)
      val () = checkBool "type=text is unchanged" (true, #summary xh = SOME "x & y")
      fun xhtml markup =
        #title (List.hd (#items (atomWith
          ("<entry><title type=\"xhtml\">" ^ markup ^ "</title></entry>"))))
      val () = checkString "prefixed div" ("A <i>b</i>",
                 xhtml "<h:div xmlns:h=\"http://www.w3.org/1999/xhtml\">A <h:i>b</h:i></h:div>")
      val () = checkString "div without a namespace" ("<i>b</i>", xhtml "<div><i>b</i></div>")
      val () = checkString "markup of another namespace keeps its declaration"
                 ("<i>x<m:mi xmlns:m=\"urn:m\">y</m:mi></i>",
                  xhtml "<div xmlns=\"http://www.w3.org/1999/xhtml\">\
                        \<i>x<m:mi xmlns:m=\"urn:m\">y</m:mi></i></div>")
      (* m is declared outside the text, which must be readable on its own *)
      val outer = xhtml "<div xmlns=\"http://www.w3.org/1999/xhtml\" xmlns:m=\"urn:m\">\
                        \<m:mi>y</m:mi></div>"
      val () = checkBool "a declaration outside the text is added"
                 (true, (Xml.nsOf (Xml.parse outer) = SOME "urn:m") handle Xml.Xml _ => false)

      (* ---- RSS parsing ------------------------------------------------- *)
      val rss = F.parseRss rssDoc
      val () = section "parseRss: channel fields"
      val () = checkString "title" ("Example Feed", #title rss)
      val () = checkString "link" ("http://example.org/", #link rss)
      val () = checkString "description" ("A sample feed", #description rss)
      val () = checkBool "channel updated (lastBuildDate)"
                 (true, #updated rss = SOME d1)
      val () = checkInt "item count" (2, List.length (#items rss))

      val it1 = List.nth (#items rss, 0)
      val it2 = List.nth (#items rss, 1)
      val () = section "parseRss: item fields"
      val () = checkString "item1 title" ("First post", #title it1)
      val () = checkString "item1 link" ("http://example.org/1", #link it1)
      val () = checkBool "item1 guid" (true, #id it1 = SOME "http://example.org/1")
      val () = checkBool "item1 summary"
                 (true, #summary it1 = SOME "The first item")
      val () = checkBool "item1 updated (pubDate)" (true, #updated it1 = SOME d1)
      val () = checkBool "item1 published none" (true, #published it1 = NONE)
      val () = checkString "item2 title" ("Second post", #title it2)
      val () = checkBool "item2 updated (pubDate)" (true, #updated it2 = SOME d2)

      (* ---- Atom parsing ------------------------------------------------ *)
      val atom = F.parseAtom atomDoc
      val () = section "parseAtom: feed fields"
      val () = checkString "title" ("Example Feed", #title atom)
      val () = checkString "link" ("http://example.org/", #link atom)
      val () = checkBool "feed updated" (true, #updated atom = SOME d1)
      val () = checkInt "entry count" (2, List.length (#items atom))

      val at1 = List.nth (#items atom, 0)
      val at2 = List.nth (#items atom, 1)
      val () = section "parseAtom: entry fields"
      val () = checkString "entry1 title" ("First post", #title at1)
      val () = checkBool "entry1 id" (true, #id at1 = SOME "urn:example:1")
      val () = checkBool "entry1 summary"
                 (true, #summary at1 = SOME "The first item")
      val () = checkBool "entry1 updated" (true, #updated at1 = SOME d1)
      val () = checkBool "entry2 updated" (true, #updated at2 = SOME d2)

      (* ---- auto-detect ------------------------------------------------- *)
      val () = section "parse: auto-detect root"
      val () = checkBool "detects <rss>" (true, F.parse rssDoc = rss)
      val () = checkBool "detects <feed>" (true, F.parse atomDoc = atom)

      (* ---- round-trips ------------------------------------------------- *)
      val () = section "round-trip: RSS -> toRss -> RSS"
      val () = checkBool "structurally equal"
                 (true, F.parseRss (F.toRss rss) = rss)

      val () = section "round-trip: Atom -> toAtom -> Atom"
      val () = checkBool "structurally equal"
                 (true, F.parseAtom (F.toAtom atom) = atom)

      (* ---- cross-format conversion ------------------------------------- *)
      (* The RSS model uses only fields Atom can also express, so RSS -> model
         -> Atom -> model is the identity on the model. *)
      val () = section "cross-format: RSS -> toAtom -> parseAtom"
      val () = checkBool "RSS model survives Atom round-trip"
                 (true, F.parseAtom (F.toAtom rss) = rss)

      (* ---- elements Atom requires --------------------------------------- *)
      val () = section "toAtom always writes id and updated"
      fun item (link, id, published, updated) : F.item =
        { title = "I", link = link, id = id, summary = NONE, content = NONE
        , published = published, updated = updated, author = NONE }
      fun feed (link, updated, items) : F.feed =
        { title = "T", link = link, description = "", updated = updated, items = items }
      fun back f = SOME (F.parseAtom (F.toAtom f)) handle _ => NONE
      fun entryOf f = case back f of
                        SOME { items = [i], ... } => SOME i
                      | _ => NONE
      fun entryId i = Option.map #id (entryOf (feed ("http://f/", SOME d1, [i])))
      fun entryUpdated (upd, i) = Option.map #updated (entryOf (feed ("http://f/", upd, [i])))
      val () = check "entry id falls back to link"
                 (entryId (item ("http://f/1", NONE, NONE, SOME d1)) = SOME (SOME "http://f/1"))
      val () = check "an empty entry id does too"
                 (entryId (item ("http://f/1", SOME "", NONE, SOME d1)) = SOME (SOME "http://f/1"))
      val () = check "entry id is kept"
                 (entryId (item ("http://f/1", SOME "urn:1", NONE, SOME d1)) = SOME (SOME "urn:1"))
      val () = check "entry updated is kept"
                 (entryUpdated (SOME d1, item ("http://f/1", NONE, SOME d1, SOME d2)) = SOME (SOME d2))
      val () = check "entry updated falls back to published"
                 (entryUpdated (SOME d1, item ("http://f/1", NONE, SOME d2, NONE)) = SOME (SOME d2))
      val () = check "then to the feed's date"
                 (entryUpdated (SOME d1, item ("http://f/1", NONE, NONE, NONE)) = SOME (SOME d1))
      fun feedUpdated items = Option.map #updated (back (feed ("http://f/", NONE, items)))
      fun dated (p, u) = item ("http://f/1", NONE, p, u)
      val () = check "feed updated falls back to the newest item"
                 (feedUpdated [dated (NONE, SOME d1), dated (SOME d2, NONE), dated (NONE, NONE)]
                  = SOME (SOME d2))
      val () = check "in any order"
                 (feedUpdated [dated (NONE, SOME d2), dated (NONE, SOME d1)] = SOME (SOME d2))
      val () = check "an undated item then gets the same date"
                 (Option.map (List.map #updated o #items)
                    (back (feed ("http://f/", NONE, [dated (NONE, NONE), dated (NONE, SOME d2)])))
                  = SOME [SOME d2, SOME d2])
      val () = check "an item without a link has no <link>"
                 ((not (String.isSubstring "href=\"\""
                          (F.toAtom (feed ("http://f/", SOME d1,
                                           [item ("", SOME "urn:1", NONE, NONE)])))))
                  handle _ => false)
      (* nothing to derive from: the rest is still written, and reads back *)
      fun survives f = back f = SOME f
      val () = check "no feed link" (survives (feed ("", SOME d1, [])))
      val () = check "an Atom feed without a link converts"
                 (survives (F.parseAtom
                    "<feed xmlns=\"http://www.w3.org/2005/Atom\"><title>T</title><id>urn:f</id></feed>"))
      val () = check "no date anywhere"
                 (survives (feed ("http://f/", NONE, [item ("http://f/1", SOME "urn:1", NONE, NONE)])))
      val () = check "no entry id or link"
                 (survives (feed ("http://f/", SOME d1, [item ("", NONE, NONE, SOME d1)])))

      (* ---- error handling ---------------------------------------------- *)
      val () = section "errors"
      val () = checkRaises "parseRss on Atom doc"
                 (fn () => F.parseRss atomDoc)
      val () = checkRaises "parse on non-XML"
                 (fn () => F.parse "this is not xml")
    in
      Harness.run ()
    end

  val run = runAll
end
