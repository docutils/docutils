#!/usr/bin/env python3
# :Copyright: © 2026 Günter Milde.
# :License: Released under the terms of the `2-Clause BSD license`_, in short:
#
#    Copying and distribution of this file, with or without modification,
#    are permitted in any medium without royalty provided the copyright
#    notice and this notice are preserved.
#    This file is offered as-is, without any warranty.
#
# .. _2-Clause BSD license: https://opensource.org/licenses/BSD-2-Clause

# :Id: $Id$

"""
Dummy components that do not inherit from the Docutils component classes.

Broken reader, parser, and writer to test `get_*_class()` error reporting.

There is no problem with reader, parser, and writer in one module.
However, they must inherit from the respective Docutils component
so that incompatible modules can be easily spotted and reported.
"""


class Reader:
    pass


class Parser:
    pass


class Writer:
    pass
