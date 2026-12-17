#! /usr/bin/env python3

# $Id$
# Author: grubert
# Maintainer: docutils-develop@lists.sourceforge.net
# Copyright: This module has been placed in the public domain.

"""
test get_writer_class
"""

from pathlib import Path
import sys
import unittest

# Prepend the "docutils root" to the Python library path
# so we import the local `docutils` and `test` packages.
# Ensure `test` package can be loaded also if not running as __main__
# (required by ``python -m unittest``
DOCUTILS_ROOT = Path(__file__).resolve().parents[2]
if str(DOCUTILS_ROOT) not in sys.path:
    sys.path.insert(0, str(DOCUTILS_ROOT))

from docutils import writers                   # noqa: E402
from docutils.writers import get_writer_class  # noqa: E402


class GetWriterClassTestCase(unittest.TestCase):

    def test_registered_writers(self):
        self.assertEqual(get_writer_class('null'), writers.null.Writer)
        self.assertEqual(get_writer_class('html5'),
                         writers.html5_polyglot.Writer)
        self.assertEqual(get_writer_class('docutils_xml'),
                         writers.docutils_xml.Writer)
        self.assertEqual(get_writer_class('ManPage'), writers.manpage.Writer)

    def test_bogus_writer(self):
        with self.assertRaisesRegex(ImportError, "No module named 'nope'"):
            get_writer_class('nope')

    def test_broken_writer(self):
        # requires local-broken-components.py in "test root" directory
        with self.assertRaisesRegex(ImportError, ' is no Docutils writer.'):
            get_writer_class('test.local-broken-components')

    def test_local_writer(self):
        # requires local-writer.py in "test root" directory
        writer_class = get_writer_class('test.local-writer')
        self.assertEqual(writer_class.supported, ('dummy', ))


if __name__ == '__main__':
    unittest.main()
