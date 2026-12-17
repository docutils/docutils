#! /usr/bin/env python3

# $Id$
# Author: grubert abadger1999
# Maintainer: docutils-develop@lists.sourceforge.net
# Copyright: This module has been placed in the public domain.

"""test `docutils.parsers.get_parser_class()`"""

from pathlib import Path
import sys
import unittest

# Prepend the "docutils root" to the Python library path
# so we import the local `docutils` and `test` packages.
# ensure `test` package can be loaded also if not running as __main__
# (required by ``python -m unittest``
DOCUTILS_ROOT = Path(__file__).resolve().parents[2]
if str(DOCUTILS_ROOT) not in sys.path:
    sys.path.insert(0, str(DOCUTILS_ROOT))

from docutils import parsers                   # noqa: E402
from docutils.core import publish_string       # noqa: E402
from docutils.parsers import get_parser_class  # noqa: E402
try:
    md_parser_class = get_parser_class('myst')
except ImportError:
    md_parser_class = None


class GetParserClassTestCase(unittest.TestCase):

    def test_registered_parsers(self):
        self.assertEqual(get_parser_class('null'), parsers.null.Parser)
        self.assertEqual(get_parser_class('rst'), parsers.rst.Parser)
        self.assertEqual(get_parser_class('docutils_xml'),
                         parsers.docutils_xml.Parser)

    def test_registered_parsers_case_folding(self):
        self.assertEqual(get_parser_class('reStructuredText'),
                         parsers.rst.Parser)
        get_parser_class('reStructuredText')
        self.assertEqual(get_parser_class('XML'), parsers.docutils_xml.Parser)

    def test_bogus_parser(self):
        with self.assertRaisesRegex(ImportError, "No module named 'nope'"):
            get_parser_class('nope')

    def test_broken_parser(self):
        # requires local-broken-components.py in "test root" directory
        with self.assertRaisesRegex(ImportError, ' is no Docutils parser.'):
            get_parser_class('test.local-broken-components')

    def test_local_parser(self):
        # requires local-parser.py in "test root" directory
        parser_class = get_parser_class('test.local-parser')
        self.assertEqual(parser_class.supported, ('dummy', ))


@unittest.skipUnless(md_parser_class is None, '"myst" module found.')
class MystMissingTests(unittest.TestCase):

    def test_missing_parser_message(self):
        # match multiline message (?s) = re.DOTALL "." also matches newline
        with self.assertRaisesRegex(
            ImportError, '(?s)Parser "myst" not found.*myst_parser'):
            publish_string('test data', parser='myst')


if __name__ == '__main__':
    unittest.main()
