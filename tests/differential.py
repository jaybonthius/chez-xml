#!/usr/bin/env python3
"""Compares the reader with Expat, event by event.

The cases are the documents of the conformance suite, documents made here,
random mutations of both, and the files of any folders given.
"""

import argparse
import collections
import io
import os
import random
import re
import subprocess
import sys
import tempfile
from xml.parsers import expat

SEPARATOR = "\x0c"


class Refused(Exception):
    pass


def escape(s):
    if s is None:
        return "-"
    return "".join(c if " " <= c <= "~" and c != "\\" else "\\%X;" % ord(c) for c in s)


def split_name(name):
    parts = name.split(SEPARATOR)
    if len(parts) == 1:
        return None, parts[0], None
    if len(parts) == 2:
        return parts[0], parts[1], None
    return parts[0], parts[1], parts[2]


def expat_events(data):
    lines = []
    text = []
    doctype_instructions = None

    def line(kind, *fields):
        lines.append("\t".join([kind, *map(escape, fields)]))

    def flush():
        if text:
            line("T", "".join(text))
            text.clear()

    def start(name, attributes):
        flush()
        line("S", *split_name(name))
        for i in range(0, len(attributes), 2):
            line("A", *split_name(attributes[i]), attributes[i + 1])

    def end(name):
        flush()
        line("E", *split_name(name))

    def declaration(prefix, uri):
        flush()
        line("N", prefix, uri)

    def comment(data):
        if doctype_instructions is None:
            flush()
            line("C", data)

    def instruction(target, value):
        if doctype_instructions is None:
            flush()
            line("P", target, value)
        else:
            doctype_instructions.append((target, value))

    def start_doctype(name, system, public, internal):
        nonlocal doctype_instructions
        doctype_instructions = []
        line("D", name, system, public)

    def end_doctype():
        nonlocal doctype_instructions
        for target, value in doctype_instructions:
            line("P", target, value)
        doctype_instructions = None

    def skipped(name, is_parameter):
        if not is_parameter:
            raise Refused("skipped entity")

    def external(context, base, system, public):
        # The external subset and parameter entities have no context.
        if context is not None:
            raise Refused("external entity")
        return 1

    p = expat.ParserCreate(namespace_separator=SEPARATOR)
    p.namespace_prefixes = True
    p.ordered_attributes = True
    p.buffer_text = True
    p.SetParamEntityParsing(expat.XML_PARAM_ENTITY_PARSING_UNLESS_STANDALONE)
    p.StartElementHandler = start
    p.EndElementHandler = end
    p.StartNamespaceDeclHandler = declaration
    p.CharacterDataHandler = text.append
    p.CommentHandler = comment
    p.ProcessingInstructionHandler = instruction
    p.StartDoctypeDeclHandler = start_doctype
    p.EndDoctypeDeclHandler = end_doctype
    p.SkippedEntityHandler = skipped
    p.ExternalEntityRefHandler = external
    try:
        p.Parse(data, True)
    except expat.ExpatError as e:
        return lines, ("%s" % e, p.ErrorByteIndex)
    except (Refused, LookupError, ValueError) as e:
        return lines, (str(e), p.CurrentByteIndex)
    flush()
    return lines, None


GPX = """<?xml version="1.0" encoding="UTF-8"?>
<gpx version="1.1" creator="made up" xmlns="http://www.topografix.com/GPX/1/1"
     xmlns:gpxtpx="http://www.garmin.com/xmlschemas/TrackPointExtension/v1">
 <metadata><name>Caf\u00e9 loop &amp; back</name></metadata>
 <trk><type>running</type><trkseg>
  <trkpt lat="1.5" lon="-2.25"><ele>10.0</ele><time>2000-01-01T00:00:00Z</time>
   <extensions><gpxtpx:TrackPointExtension><gpxtpx:hr>120</gpxtpx:hr></gpxtpx:TrackPointExtension></extensions>
  </trkpt>
  <!-- a gap -->
  <trkpt lat="1.6" lon="-2.3"/>
 </trkseg></trk>
</gpx>
"""

TCX = """<?xml version="1.0"?>
<TrainingCenterDatabase xmlns="urn:tcx" xmlns:ns3="urn:ext" xmlns:xsi="urn:xsi"
    xsi:schemaLocation="urn:tcx t.xsd">\r
  <Activities><Activity Sport="Biking"><Id>2000-01-01T00:00:00Z</Id>\r
    <Lap StartTime="2000-01-01T00:00:00Z"><Track><Trackpoint>
      <Extensions><ns3:TPX><ns3:Watts>200</ns3:Watts></ns3:TPX></Extensions>
    </Trackpoint></Track></Lap></Activity></Activities>
</TrainingCenterDatabase>
"""

DTD = """<?xml version="1.0" standalone="no"?>
<!DOCTYPE a [
<!ELEMENT a (#PCDATA|b)*>
<!ENTITY inner "in&#38;#38;ner">
<!ATTLIST a xmlns:p CDATA #FIXED "urn:p" n NMTOKENS " x   y " c CDATA "&inner;">
<!ENTITY outer "<b k='&inner;'>t&inner;</b>">
<!ENTITY % more "<!ENTITY late 'late&#13;'>">
%more;
<?in the dtd?>
<!NOTATION n SYSTEM "n">
]>
<a>&outer; &late; <![CDATA[<]]>&lt;<p:c p:k="1&#9;2\t3\r\n4"/></a>
"""

PIECES = [s.encode() for s in [
    "<", ">", "&", ";", "'", '"', "=", " ", "/", "!", "?", "-", "[", "]", "%", "#", "(", ")", "|",
    ":", "x", "0", "&inner;", "&late;", "<!--", "-->", "<![CDATA[", "]]>", "<!ENTITY ",
    "<!DOCTYPE ", "%more;", "<?", "?>", "</", "/>", "xmlns", "xmlns:p=''", "xmlns:p='urn:p'",
    "&#0;", "&#38;", "\r", "\n", "\t", "\u00e9", "\U00010000", "\ufffe", "<b>", "</b>",
    "SYSTEM 's' ", "standalone='yes'", "#FIXED ", "NMTOKEN ",
]]


def mutate(data, rng):
    at = rng.randrange(len(data) + 1)
    drop = rng.randrange(4)
    choice = rng.randrange(6)
    if choice < 3:
        insert = rng.choice(PIECES)
    elif choice == 3:
        insert = bytes([rng.randrange(256)])
    elif choice == 4:
        start = rng.randrange(len(data) + 1)
        insert = data[start:start + rng.randrange(40)]
    else:
        insert = b""
    return data[:at] + insert + data[at + drop:]


def cases(args):
    rng = random.Random(args.seed)
    made = [s.encode() for s in (GPX, TCX, DTD)]
    utf16_gpx = GPX.replace('encoding="UTF-8"', 'encoding="UTF-16"')
    made += [utf16_gpx.encode("utf-16"), DTD.encode("utf-16")]
    suite = []
    for root, _, files in sorted(os.walk(args.suite)):
        for name in sorted(files):
            if name.endswith((".xml", ".ent")):
                with open(os.path.join(root, name), "rb") as f:
                    suite.append((os.path.join(root, name), f.read()))
    for folder in args.corpus:
        for name in sorted(os.listdir(folder)):
            with open(os.path.join(folder, name), "rb") as f:
                yield "corpus", os.path.join(folder, name), f.read()
    for i, data in enumerate(made):
        yield "made", "made %d" % i, data
    for path, data in suite:
        yield "suite", path, data
    small = made + [data for _, data in suite if 0 < len(data) < 3000]
    for i in range(args.mutations):
        data = rng.choice(made[:3] if i % 2 else small)
        for _ in range(rng.choice([1, 1, 1, 2, 3])):
            data = mutate(data, rng)
        yield "mutated", "mutation %d of seed %d" % (i, args.seed), data


def declared_encoding(data):
    m = re.match(rb"(?:\xef\xbb\xbf)?<\?xml[^>]*?encoding\s*=\s*[\"']([^\"']*)", data)
    return m.group(1).decode("latin-1") if m else None


def unescape(s):
    return re.sub(r"\\([0-9A-F]+);", lambda m: chr(int(m.group(1), 16)), s)


# The names we read: those of the events, and those the DTD declares.
def names_in(data, events):
    for line in events:
        kind, *fields = line.split("\t")
        if kind in ("S", "A"):
            for name in fields[1:3]:
                if name != "-":
                    yield unescape(name)
        elif kind in ("P", "D"):
            yield unescape(fields[0])
    text = data.decode("utf-16" if data[:2] in (b"\xff\xfe", b"\xfe\xff") else "utf-8", "replace")
    text = re.sub(r"&#x([0-9a-fA-F]+);", lambda m: chr(min(int(m.group(1), 16), 0x10FFFF)), text)
    declared = r"<!(?:ELEMENT|ATTLIST|ENTITY|NOTATION|DOCTYPE)\s+(?:%\s+)?([^\s>(\"']+)"
    referenced = r"[&%]([^\s;#&%<>\"']+);"
    tags = r"</?([^\s<>/!?&\"'=]+)"
    for pattern in (declared, referenced, tags):
        yield from re.findall(pattern, text)
    # Any other name in the DTD that is not ASCII.
    subset = re.search(r"<!DOCTYPE.*\]\s*>", text, re.S)
    if subset:
        for token in re.findall(r"[^\s<>/!?&\"'=()|,*+#%\[\];]+", subset.group()):
            if not token.isascii():
                yield token


def fourth_edition_name(name):
    try:
        p = expat.ParserCreate()
        p.Parse(("<%s/>" % name).encode(), True)
        return True
    except (expat.ExpatError, UnicodeError):
        return False


# Where the two are known to part, each for a reason. ours and theirs are
# (events, error or None).
def known_difference(data, ours, theirs):
    our_error = ours[1]
    their_error = theirs[1]
    encoding = declared_encoding(data)
    if our_error and encoding and encoding.lower() not in ("utf-8", "utf-16", "utf-16le", "utf-16be"):
        return "an encoding only Expat reads"
    utf16_no_mark = data[:2] in (b"<\x00", b"\x00<")
    if our_error and "declared encoding is not" in our_error and utf16_no_mark:
        return "Expat takes UTF-16 with no byte order mark as UTF-16"
    utf16_mark = data[:2] in (b"\xff\xfe", b"\xfe\xff")
    if our_error and "inside a character" in our_error and utf16_mark and len(data) % 2:
        return "Expat ignores an odd byte at the end of UTF-16"
    if our_error and not their_error and "inside a declaration" in our_error:
        return "Expat stops checking after a parameter entity it skips"
    if our_error and "XML version" in our_error:
        return "Expat takes any version number"
    if their_error and not our_error:
        if not all(map(fourth_edition_name, names_in(data, ours[0]))):
            return "a fifth edition name"
    if not our_error and not their_error:
        def normalized(line):
            return line.replace("\\D;\\A;", "\\A;").replace("\\D;", "\\A;")

        if all(a == b or (a.startswith("D\t") and a == normalized(b))
               for a, b in zip(ours[0], theirs[0])) and len(ours[0]) == len(theirs[0]):
            return "Expat keeps carriage returns in a system identifier"
    if our_error and not their_error:
        # After a parameter entity, an undeclared entity is only a validity
        # error, which Expat passes over as it does an unread one.
        if "was not read" in our_error or "not declared" in our_error and b"%" in data:
            return "Expat drops a reference it has no declaration for"
    return None


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--scheme", default="scheme")
    parser.add_argument("--libdirs", required=True)
    parser.add_argument("--suite", required=True)
    parser.add_argument("--mutations", type=int, default=50000)
    parser.add_argument("--seed", type=int, default=1)
    parser.add_argument("--keep", help="keep the cases that differ in this folder")
    parser.add_argument("corpus", nargs="*")
    args = parser.parse_args()

    counts = collections.Counter()
    offsets = collections.Counter()
    unexplained = []
    with tempfile.TemporaryDirectory() as folder:
        batch = list(cases(args))
        paths = []
        for i, (_, _, data) in enumerate(batch):
            paths.append(os.path.join(folder, "%d.xml" % i))
            with open(paths[-1], "wb") as f:
                f.write(data)
        listing = os.path.join(folder, "cases")
        with open(listing, "w") as f:
            f.write("".join(p + "\n" for p in paths))
        subprocess.run([args.scheme, "-q", "--libdirs", args.libdirs, "--program",
                        "tests/events.sps", listing], check=True)
        for (kind, label, data), path in zip(batch, paths):
            with open(path + ".events", encoding="ascii") as f:
                lines = f.read().splitlines()
            error = None
            if lines and lines[-1].startswith("ERR\t"):
                _, offset, error = lines.pop().split("\t")
            ours = lines, error
            theirs = expat_events(data)
            # A refused document of our own making compares nothing after the
            # refusal, here or in its mutations.
            if kind == "made" and (error or theirs[1]):
                counts[kind, "REFUSED"] += 1
                unexplained.append((label, data, ours, theirs))
            elif error and theirs[1]:
                counts[kind, "both refuse"] += 1
                offsets[int(offset) - theirs[1][1]] += 1
            elif not error and not theirs[1] and lines == theirs[0]:
                counts[kind, "same events"] += 1
            else:
                reason = known_difference(data, ours, (theirs[0], theirs[1] and theirs[1][0]))
                if reason:
                    counts[kind, "known: " + reason] += 1
                else:
                    counts[kind, "UNEXPLAINED"] += 1
                    unexplained.append((label, data, ours, theirs))

    for (kind, outcome), n in sorted(counts.items()):
        print("%-8s %-55s %7d" % (kind, outcome, n))
    total = sum(offsets.values())
    if total:
        near = sum(n for d, n in offsets.items() if d == 0)
        print("both refuse: %d of %d at the same byte offset" % (near, total))
    print("unexplained differences: %d" % len(unexplained))
    for i, (label, data, ours, theirs) in enumerate(unexplained):
        if args.keep:
            os.makedirs(args.keep, exist_ok=True)
            with open(os.path.join(args.keep, "%d.xml" % i), "wb") as f:
                f.write(data)
        if i < 10:
            print("--", label)
            if len(data) < 600:
                print("  ", data)
            print("   ours:  ", ours[1] or "accepted")
            print("   expat: ", theirs[1][0] if theirs[1] else "accepted")
            if not ours[1] and not theirs[1]:
                for a, b in zip(ours[0] + ["(end)"] * 9, theirs[0] + ["(end)"] * 9):
                    if a != b:
                        print("   first difference:", repr(a[:200]), "against", repr(b[:200]))
                        break
    return 1 if unexplained else 0


if __name__ == "__main__":
    sys.exit(main())
