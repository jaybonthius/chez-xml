"""Prints for each file the median ms of Expat with no handlers, Expat with
handlers that do nothing, and ElementTree's tree."""

import sys
import time
import xml.etree.ElementTree as ET
from xml.parsers import expat


def silent(data):
    expat.ParserCreate(namespace_separator=" ").Parse(data, True)


def handled(data):
    p = expat.ParserCreate(namespace_separator=" ")
    p.buffer_text = True
    p.StartElementHandler = lambda name, attributes: None
    p.EndElementHandler = lambda name: None
    p.CharacterDataHandler = lambda text: None
    p.Parse(data, True)


def median_ms(run, data):
    for _ in range(3):
        run(data)
    times = []
    while len(times) < 10 or sum(times) < 1000:
        start = time.perf_counter()
        run(data)
        times.append((time.perf_counter() - start) * 1000)
    times.sort()
    return times[len(times) // 2]


for path in sys.argv[1:]:
    with open(path, "rb") as f:
        data = f.read()
    print(median_ms(silent, data), median_ms(handled, data), median_ms(ET.fromstring, data))
