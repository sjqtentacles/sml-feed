(* feed.sml

   Unified RSS 2.0 / Atom 1.0 feed model over the vendored sml-xml DOM and
   sml-datetime instants. Pure and deterministic: element/attribute ordering on
   output is fixed and no system clock is consulted (timestamps come from the
   input data). Byte-identical under MLton and Poly/ML. *)

structure Feed :> FEED =
struct
  type datetime = DateTime.datetime

  type item =
    { title     : string
    , link      : string
    , id        : string option
    , summary   : string option
    , content   : string option
    , published : datetime option
    , updated   : datetime option
    , author    : string option }

  type feed =
    { title       : string
    , link        : string
    , description : string
    , updated     : datetime option
    , items       : item list }

  exception Feed of string

  val atomNs  = "http://www.w3.org/2005/Atom"
  val xmlDecl = "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"

  (* ---- RFC date helpers -------------------------------------------------- *)

  val dayNames = ["Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"]
  val monNames =
    ["Jan", "Feb", "Mar", "Apr", "May", "Jun",
     "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"]

  fun pad2 n =
    let val s = Int.toString n
    in if String.size s >= 2 then s else "0" ^ s end

  fun nth (xs, i) = List.nth (xs, i)

  (* ---- checked parsing primitives (never raise) ------------------------- *)

  (* A run of `lo` to `hi` decimal digits and nothing else. No caller passes
     hi > 4, so the conversion cannot overflow. *)
  fun digits (lo, hi) s : int option =
    if String.size s >= lo andalso String.size s <= hi
       andalso CharVector.all Char.isDigit s
    then Int.fromString s
    else NONE

  (* RFC 3339 allows four-digit years only, and epoch arithmetic on far larger
     years would overflow MLton's 32-bit int; both parsers keep to this range. *)
  fun yearInRange y = y >= 0 andalso y <= 9999

  fun checkYear (d : datetime) =
    if yearInRange (#year (#date d)) then SOME d else NONE

  fun formatRfc822 (d : datetime) : string =
    let
      val { date, time } = d
      val { year, month, day } = date
      val { hour, minute, second, ... } = time
      val dow = nth (dayNames, DateTime.dayOfWeek date)
      val mon = nth (monNames, month - 1)
    in
      dow ^ ", " ^ pad2 day ^ " " ^ mon ^ " "
      (* four digits, so that parseRfc822 does not take it for a short year *)
      ^ StringCvt.padLeft #"0" 4 (Int.toString year) ^ " "
      ^ pad2 hour ^ ":" ^ pad2 minute ^ ":" ^ pad2 second ^ " GMT"
    end

  fun upper s = String.map Char.toUpper s

  (* 1-based month index from an English abbreviation, in any letter case;
     NONE on a bad name. *)
  fun monthIndex name =
    let
      val name = upper name
      fun go (_, []) = NONE
        | go (i, m :: ms) = if upper m = name then SOME i else go (i + 1, ms)
    in go (1, monNames) end

  (* The year token: four digits are literal; RFC 2822 section 4.3 reads 00-49
     as 20xx, and 50-99 or any three digits as 1900 plus the value. *)
  fun yearOf s =
    case digits (2, 4) s of
      NONE => NONE
    | SOME y =>
        SOME (case String.size s of
                4 => y
              | 2 => if y <= 49 then 2000 + y else 1900 + y
              | _ => 1900 + y)

  (* The named zones of RFC 822 section 5.1, in hours east of UTC. The
     single-letter military zones other than Z are left out: RFC 2822 section
     4.3 notes that RFC 822 defined their signs wrongly. *)
  val zoneHours =
    [ ("GMT", 0), ("UT", 0), ("UTC", 0), ("Z", 0)
    , ("EST", ~5), ("EDT", ~4), ("CST", ~6), ("CDT", ~5)
    , ("MST", ~7), ("MDT", ~6), ("PST", ~8), ("PDT", ~7) ]

  (* Minutes east of UTC for an RFC-822 zone token (a name in any letter case,
     or a sign and four digits HHMM); NONE on an unknown or malformed one. *)
  fun tzOffsetMinutes tz : int option =
    case List.find (fn (z, _) => z = upper tz) zoneHours of
      SOME (_, h) => SOME (h * 60)
    | NONE =>
        if String.size tz = 5
           andalso (String.sub (tz, 0) = #"+" orelse String.sub (tz, 0) = #"-")
        then
          case (digits (2, 2) (String.substring (tz, 1, 2)),
                digits (2, 2) (String.substring (tz, 3, 2))) of
            (SOME hh, SOME mm) =>
              if hh <= 23 andalso mm <= 59
              then SOME ((if String.sub (tz, 0) = #"-" then ~1 else 1) * (hh * 60 + mm))
              else NONE
          | _ => NONE
        else NONE

  fun parseRfc822 s =
    let
      val ws = fn c => c = #" " orelse c = #"\t" orelse c = #"\r" orelse c = #"\n"
      val toks0 = String.tokens ws s
      (* drop a leading day-of-week token ("Mon,") if present *)
      val toks =
        case toks0 of
          (t :: rest) =>
            if String.size t > 0 andalso String.sub (t, String.size t - 1) = #","
            then rest else toks0
        | [] => []
      infix >>=
      fun (x >>= f) = case x of SOME v => f v | NONE => NONE
    in
      (* Every field is parsed through a checked conversion that yields NONE
         on a malformed token, and the date and time are validated before any
         arithmetic, so a hostile date threads straight to the documented NONE
         result and behaves identically on MLton and Poly/ML. *)
      case toks of
        [dd, mon, yyyy, hms, tz] =>
          digits (1, 2) dd  >>= (fn day =>
          monthIndex mon    >>= (fn month =>
          yearOf yyyy       >>= (fn year =>
          (case String.tokens (fn c => c = #":") hms of
             [a, b, c] =>
               digits (1, 2) a >>= (fn h =>
               digits (1, 2) b >>= (fn mi =>
               digits (1, 2) c >>= (fn sec => SOME (h, mi, sec))))
           | [a, b] =>                       (* the seconds are optional *)
               digits (1, 2) a >>= (fn h =>
               digits (1, 2) b >>= (fn mi => SOME (h, mi, 0)))
           | _ => NONE)              >>= (fn (h, mi, sec) =>
          tzOffsetMinutes tz >>= (fn off =>
          let
            (* sml-datetime has no leap seconds, so second 60 is checked and
               shifted as 59 and put back afterwards; offsets are whole
               minutes and leave the seconds alone *)
            val leap = sec = 60
            val base : datetime =
              { date = { year = year, month = month, day = day }
              , time = { hour = h, minute = mi
                       , second = if leap then 59 else sec, nano = 0 } }
            fun restore ({ date, time = { hour, minute, second, nano } } : datetime) =
              { date = date
              , time = { hour = hour, minute = minute
                       , second = if leap then 60 else second, nano = nano } }
          in
            if not (DateTime.isValidDateTime base) then NONE
            else if off = 0 then SOME (restore base)
            else Option.map restore
                   (checkYear (DateTime.fromEpochSecond
                                 (DateTime.toEpochSecond base
                                  - LargeInt.fromInt (off * 60))))
          end)))))
      | _ => NONE
    end

  fun formatRfc3339 (d : datetime) = DateTime.formatDateTimeISO d
  fun parseRfc3339 s =
    (* look at the year first: parseDateTimeISO goes through epoch arithmetic *)
    case DateTime.parseISO
           (Substring.string (Substring.takel (fn c => c <> #"T") (Substring.full s))) of
      NONE => NONE
    | SOME { year, ... } =>
        if yearInRange year
        then (case DateTime.parseDateTimeISO s of
                SOME d => checkYear d
              | NONE => NONE)
        else NONE

  (* ---- XML DOM helpers --------------------------------------------------- *)

  (* A core RSS or Atom element is in the same namespace as its parent (none
     for RSS, Atom's own for Atom). Comparing it keeps extension elements such
     as <atom:link> or <itunes:author> from passing for core ones. *)
  fun isCoreChild name node =
    let val parentNs = Xml.nsOf node
    in fn Xml.Element { name = n, ns, ... } => n = name andalso ns = parentNs
        | _ => false
    end

  fun childElement name node =
    List.find (isCoreChild name node) (Xml.children node)

  fun childElements name node =
    List.filter (isCoreChild name node) (Xml.children node)

  fun childTextOpt name node =
    case childElement name node of
      SOME e => SOME (Xml.textContent e)
    | NONE => NONE

  fun getText name node =
    case childTextOpt name node of SOME t => t | NONE => ""

  (* `node` without the namespace `ns` on it and on what it holds, so that
     Xml.render adds no xmlns to it. Elements of another namespace are left as
     they are, with their contents: those need their declarations. *)
  fun dropNs ns node =
    case node of
      Xml.Element { name, ns = ns', attrs, children } =>
        if ns' = ns
        then Xml.Element { name = name, ns = NONE, attrs = attrs
                         , children = List.map (dropNs ns) children }
        else node
    | _ => node

  (* An Atom text construct. For type="xhtml" the text is the markup inside the
     wrapper <div> (RFC 4287 section 3.1.1.3), which is a fragment in the
     namespace of that <div>, with no xmlns of its own. *)
  fun atomTextOpt name node =
    case childElement name node of
      NONE => NONE
    | SOME e =>
        let
          fun isDiv n = Xml.localName n = SOME "div"
        in
          case (Xml.getAttr e "type", List.find isDiv (Xml.children e)) of
            (SOME "xhtml", SOME d) =>
              SOME (String.concat (List.map (Xml.render o dropNs (Xml.nsOf d)) (Xml.children d)))
          | _ => SOME (Xml.textContent e)
        end

  fun getAtomText name node =
    case atomTextOpt name node of SOME t => t | NONE => ""

  (* The rel="alternate" link (the default when rel is absent, RFC 4287 section
     4.2.7.2), or failing that the first link. *)
  fun hrefOf node =
    let
      val links = childElements "link" node
      fun isAlternate e =
        case Xml.getAttr e "rel" of
          NONE => true
        | SOME r => r = "alternate"
      val chosen =
        case List.find isAlternate links of
          SOME e => SOME e
        | NONE => (case links of e :: _ => SOME e | [] => NONE)
    in
      case chosen of
        SOME e => (case Xml.getAttr e "href" of SOME h => h | NONE => "")
      | NONE => ""
    end

  fun parseDoc s =
    Xml.parse s handle Xml.Xml m => raise Feed ("malformed XML: " ^ m)

  fun rootName root =
    case Xml.localName root of
      SOME n => n
    | NONE => raise Feed "no root element"

  (* ---- RSS 2.0 ----------------------------------------------------------- *)

  fun parseRssItem node : item =
    { title     = getText "title" node
    , link      = getText "link" node
    , id        = childTextOpt "guid" node
    , summary   = childTextOpt "description" node
    , content   = NONE
    , published = NONE
    , updated   = (case childTextOpt "pubDate" node of
                     SOME t => parseRfc822 t | NONE => NONE)
    , author    = childTextOpt "author" node }

  fun parseRss s : feed =
    let
      val root = parseDoc s
      val () = if rootName root = "rss" then ()
               else raise Feed "not an RSS 2.0 document (root is not <rss>)"
      val channel =
        (* by local name alone: some feeds declare a default namespace on
           <channel> rather than on <rss> *)
        case List.find (fn n => Xml.localName n = SOME "channel") (Xml.children root) of
          SOME c => c | NONE => raise Feed "RSS document has no <channel>"
      val chUpdated =
        case childTextOpt "lastBuildDate" channel of
          SOME t => parseRfc822 t
        | NONE => (case childTextOpt "pubDate" channel of
                     SOME t => parseRfc822 t | NONE => NONE)
    in
      { title       = getText "title" channel
      , link        = getText "link" channel
      , description = getText "description" channel
      , updated     = chUpdated
      , items       = List.map parseRssItem (childElements "item" channel) }
    end

  fun toRss (f : feed) : string =
    let
      fun textElem (name, s) =
        Xml.Element { name = name, ns = NONE, attrs = [], children = [Xml.Text s] }
      fun elem (name, attrs, children) =
        Xml.Element { name = name, ns = NONE, attrs = attrs, children = children }
      fun optText name vopt =
        case vopt of SOME v => [textElem (name, v)] | NONE => []
      fun optDate name dopt =
        case dopt of SOME d => [textElem (name, formatRfc822 d)] | NONE => []
      fun itemNode (it : item) =
        elem ("item", [],
          [ textElem ("title", #title it)
          , textElem ("link", #link it) ]
          @ optText "description" (#summary it)
          @ optDate "pubDate" (#updated it)
          @ optText "guid" (#id it)
          @ optText "author" (#author it))
      val channelChildren =
        [ textElem ("title", #title f)
        , textElem ("link", #link f)
        , textElem ("description", #description f) ]
        @ optDate "lastBuildDate" (#updated f)
        @ List.map itemNode (#items f)
      val rss =
        elem ("rss", [("version", "2.0")],
          [elem ("channel", [], channelChildren)])
    in
      xmlDecl ^ Xml.render rss ^ "\n"
    end

  (* ---- Atom 1.0 ---------------------------------------------------------- *)

  fun parseAtomEntry node : item =
    { title     = getAtomText "title" node
    , link      = hrefOf node
    , id        = childTextOpt "id" node
    , summary   = atomTextOpt "summary" node
    , content   = atomTextOpt "content" node
    , published = (case childTextOpt "published" node of
                     SOME t => parseRfc3339 t | NONE => NONE)
    , updated   = (case childTextOpt "updated" node of
                     SOME t => parseRfc3339 t | NONE => NONE)
    , author    = (case childElement "author" node of
                     SOME a => childTextOpt "name" a | NONE => NONE) }

  fun parseAtom s : feed =
    let
      val root = parseDoc s
      val () = if rootName root = "feed" then ()
               else raise Feed "not an Atom 1.0 document (root is not <feed>)"
    in
      { title       = getAtomText "title" root
      , link        = hrefOf root
      , description = getAtomText "subtitle" root
      , updated     = (case childTextOpt "updated" root of
                         SOME t => parseRfc3339 t | NONE => NONE)
      , items       = List.map parseAtomEntry (childElements "entry" root) }
    end

  (* The latest of some UTC instants. Compared field by field: sml-datetime's
     epoch arithmetic would overflow MLton's int for a far-off year. *)
  fun newest (ds : datetime list) =
    let
      fun key ({ date, time } : datetime) =
        [ #year date, #month date, #day date
        , #hour time, #minute time, #second time, #nano time ]
      fun later (d, NONE) = SOME d
        | later (d, SOME m) =
            if List.collate Int.compare (key d, key m) = GREATER then SOME d else SOME m
    in List.foldl later NONE ds end

  fun firstSome [] = NONE
    | firstSome (SOME x :: _) = SOME x
    | firstSome (NONE :: rest) = firstSome rest

  fun toAtom (f : feed) : string =
    let
      (* RFC 4287 requires an id and an updated date on the feed and on every
         entry; derive a missing one where the model has something to use. *)
      fun nonEmpty s = if s = "" then NONE else SOME s
      fun entryDate (it : item) = firstSome [#updated it, #published it]
      val feedUpdated =
        firstSome [#updated f, newest (List.mapPartial entryDate (#items f))]
      fun entryId (it : item) =
        firstSome [Option.mapPartial nonEmpty (#id it), nonEmpty (#link it), #id it]
      fun textElem (name, s) =
        Xml.Element { name = name, ns = NONE, attrs = [], children = [Xml.Text s] }
      fun elem (name, attrs, children) =
        Xml.Element { name = name, ns = NONE, attrs = attrs, children = children }
      fun optText name vopt =
        case vopt of SOME v => [textElem (name, v)] | NONE => []
      fun textElemNE (name, v) = if v = "" then [] else [textElem (name, v)]
      fun optDate name dopt =
        case dopt of SOME d => [textElem (name, formatRfc3339 d)] | NONE => []
      fun authorNode aopt =
        case aopt of
          SOME a => [elem ("author", [], [textElem ("name", a)])]
        | NONE => []
      fun linkNode "" = []
        | linkNode href = [elem ("link", [("href", href)], [])]
      fun entryNode (it : item) =
        elem ("entry", [],
          [ textElem ("title", #title it) ]
          @ linkNode (#link it)
          @ optText "id" (entryId it)
          @ optDate "published" (#published it)
          @ optDate "updated" (firstSome [entryDate it, feedUpdated])
          @ optText "summary" (#summary it)
          @ optText "content" (#content it)
          @ authorNode (#author it))
      val feedChildren =
        [ textElem ("title", #title f)
        , textElem ("id", #link f) ]   (* feed-level id synthesized from link *)
        @ linkNode (#link f)
        @ textElemNE ("subtitle", #description f)
        @ optDate "updated" feedUpdated
        @ List.map entryNode (#items f)
      val feedEl =
        Xml.Element
          { name = "feed", ns = NONE
          , attrs = [("xmlns", atomNs)], children = feedChildren }
    in
      xmlDecl ^ Xml.render feedEl ^ "\n"
    end

  (* ---- auto-detect ------------------------------------------------------- *)

  fun parse s =
    let val root = parseDoc s
    in
      case rootName root of
        "rss"  => parseRss s
      | "feed" => parseAtom s
      | other  => raise Feed ("unrecognized feed root element <" ^ other ^ ">")
    end
end
