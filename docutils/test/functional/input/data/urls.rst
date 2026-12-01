External references
===================

Long URLs should be wrapped in the PDF. This can be achieved with the
``\url`` command which is used by the LaTeX writer whenever the content
(name) of a reference node equals the link URL.

Example:
  a long URL that should wrap in the output
  https://docutils.sourceforge.io/docs/user/latex.html#hyperlinks

Inside a ``\href`` or ``\url`` command, most characters are handled as
literals but backslash, double circumflex and unbalanced braces must be
escaped.  With ``\href`` or ``\url`` nested inside another command, also
"#" and "%" need escaping.

Example:
  URIs containing special characters as references in a footnote [#]_.
  The LaTeX writer escapes ``\``, ``{``, ``}``, ``^``, ``#``, and ``%``.

.. [#]
  `# <http:example.org/special#char>`__
  `$ <http:example.org/special$char>`__
  `% <http:example.org/special%25char>`__
  `& <http:example.org/special&char>`__
  `~ <http:example.org/special~char>`__
  `_ <http:example.org/special_char>`__
  `^ <http:example.org/special^char>`__
  `\ <http:example.org/special\\char>`__
  `{ <http:example.org/special{char>`__
  `} <http:example.org/special}char>`__
