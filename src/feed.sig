(* feed.sig

   A unified RSS 2.0 + Atom 1.0 feed model with parsers and generators for both
   formats, built on the vendored sml-xml DOM and sml-datetime instants.

   One `feed` value reads from (and writes to) either syndication format. Parsing
   maps the format-specific element trees onto the common model; generating walks
   the model back out to a well-formed XML document via `Xml.render`. Element and
   attribute ordering on output is fixed, so serialization is deterministic and
   byte-identical across MLton and Poly/ML.

   Dates are `DateTime.datetime` instants in UTC. RSS carries RFC-822 dates
   (`pubDate`, e.g. "Mon, 06 Sep 2021 16:45:00 GMT"); Atom carries RFC-3339 dates
   (`updated`/`published`, e.g. "2021-09-06T16:45:00Z"). Timestamps are part of
   the input data; nothing here reads the system clock. *)

signature FEED =
sig
  type datetime = DateTime.datetime

  (* A single feed entry. RSS <item> and Atom <entry> both map here. Fields are
     kept in this order on output; optional fields are emitted only when SOME. *)
  type item =
    { title     : string
    , link      : string
    , id        : string option   (* RSS <guid> / Atom <id> *)
    , summary   : string option   (* RSS <description> / Atom <summary> *)
    , content   : string option   (* Atom <content> *)
    , published : datetime option  (* Atom <published> *)
    , updated   : datetime option  (* Atom <updated> / RSS <pubDate> *)
    , author    : string option }

  (* The whole feed. RSS <channel> and the Atom <feed> root both map here. *)
  type feed =
    { title       : string
    , link        : string
    , description : string
    , updated     : datetime option
    , items       : item list }

  (* Raised on malformed input (bad XML, wrong root element, missing required
     channel/feed children). *)
  exception Feed of string

  (* Parse an RSS 2.0 document (root <rss>). *)
  val parseRss  : string -> feed
  (* Parse an Atom 1.0 document (root <feed>). *)
  val parseAtom : string -> feed
  (* Auto-detect by root element: <rss> -> parseRss, <feed> -> parseAtom. *)
  val parse     : string -> feed

  (* Serialize the model as an RSS 2.0 document (stable element ordering). *)
  val toRss  : feed -> string
  (* Serialize the model as an Atom 1.0 document (stable element ordering).
     Atom requires an id and an updated date on the feed and on each entry. The
     feed's id is its link. An entry without an id uses its link; one without
     `updated` uses `published`, then the feed's date; a feed without `updated`
     uses its newest item date. When the model has nothing to use, the output
     still lacks what Atom requires: the feed's <id> is empty if it has no link,
     and an entry's id or a date is left out. An empty link is left out. *)
  val toAtom : feed -> string

  (* RFC-822 date used by RSS <pubDate>/<lastBuildDate>, always in GMT, e.g.
     "Mon, 06 Sep 2021 16:45:00 GMT". Formatted deterministically from the
     datetime fields (sml-datetime has no RFC-822 helper).

     parseRfc822 returns NONE on any malformed input and NEVER raises,
     identically on MLton and Poly/ML. Numeric fields must be all digits and the
     date and time must exist (no 31 Feb, no hour 25), except that second 60, a
     leap second, is kept as is. The day name and the seconds are optional; month and zone names match in any letter case. Zones
     are GMT/UT/UTC/Z, EST/EDT/CST/CDT/MST/MDT/PST/PDT or +HHMM/-HHMM. A
     two-digit year means 20xx for 00-49 and 19xx for 50-99; three digits mean
     1900 plus the value. *)
  val formatRfc822 : datetime -> string
  val parseRfc822  : string -> datetime option

  (* RFC-3339 date used by Atom, e.g. "2021-09-06T16:45:00Z". parseRfc3339
     accepts years 0000-9999 and returns NONE on anything malformed. *)
  val formatRfc3339 : datetime -> string
  val parseRfc3339  : string -> datetime option
end
