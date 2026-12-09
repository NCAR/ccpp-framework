"""Line-length wrapping for generated Fortran.

Free-form Fortran ends at column 132 (``FREE_FORM_MAX_COLUMNS``) and capgen
holds the Fortran it *reads* to that limit. It has to hold the Fortran it
*writes* to a limit too, because the framework cannot rely on compiler flags
such as ``-ffree-line-length-none``. The limit used here is the stricter
:data:`GENERATED_MAX_COLUMNS`, 120.

Every cap writer goes through :func:`write_fortran` rather than calling
``open_if_changed`` itself. :func:`wrap_fortran_lines` is a pure pass over
the finished line list, so a line already within the limit is emitted
unchanged and wrapping shows up in generated output only where a line would
have overrun.

Five ways to break a line, tried in this order:

1. A logical ``if (<cond>) <stmt>`` breaks after the condition -- the one
   structural break the statement has.
2. ``use <module>, only: <symbols>`` breaks after ``only:``, one symbol per
   continuation line. This is the form ``host_cap`` already emits for its
   own long import lists.
3. Any other statement breaks after the commas that lie outside a character
   literal, packing as many items per line as fit. A comma break is legal
   at any parenthesis depth, so one over-long actual argument wraps the
   same way a long argument list does.
4. A piece with no comma to break on but with a character literal across
   the limit -- for example an ``errmsg`` -- continues the literal itself.
5. Anything else breaks after a blank or before a ``%``, failing that
   mid-token with ``&`` on both sides.

A trailing comment moves onto its own line above the statement.
"""

import logging
import re
from typing import List, Optional, Sequence, Tuple

from metadata.parse_tools import open_if_changed
from metadata.parse_tools import GENERATED_MAX_COLUMNS

# Continuation indent, in spaces added to the statement's own indent.
_USE_CONT_INDENT = 2
_CODE_CONT_INDENT = 4

# ``, only:`` with any spacing. Resolved with the *last* match in the
# statement so ``use, intrinsic :: <mod>, only: ...`` splits at the import
# list and not at the ``intrinsic`` attribute.
_ONLY_RE = re.compile(r',[ \t]*only[ \t]*:[ \t]*', re.IGNORECASE)
_USE_RE = re.compile(r'[ \t]*use\b', re.IGNORECASE)

# The opening parenthesis of a logical ``if (<cond>) <stmt>``.
_IF_RE = re.compile(r'[ \t]*if[ \t]*\(', re.IGNORECASE)


def wrap_fortran_lines(
    lines: Sequence[str],
    limit: int = GENERATED_MAX_COLUMNS,
) -> List[str]:
    """Return *lines* with every over-long line broken into continuations.

    Parameters
    ----------
    lines : sequence of str
        Generated Fortran source lines, without trailing newlines.
    limit : int
        Column limit; defaults to :data:`GENERATED_MAX_COLUMNS`.

    Returns
    -------
    list of str
        The same lines, with any line past *limit* replaced by the
        continuation block that carries the same statement.

    Examples
    --------
    A line within the limit is returned untouched:

    >>> wrap_fortran_lines(['  x = 1'])
    ['  x = 1']

    An import list breaks after ``only:``, one symbol per line:

    >>> for line in wrap_fortran_lines(
    ...     ['  use m, only: alpha, beta, gamma'], limit=30
    ... ):
    ...     print(repr(line))
    '  use m, only: &'
    '    alpha, &'
    '    beta, &'
    '    gamma'

    Anything else packs as many comma-separated items per line as fit:

    >>> for line in wrap_fortran_lines(
    ...     ['    call sub(alpha, beta, gamma, delta)'], limit=30
    ... ):
    ...     print(repr(line))
    '    call sub(alpha, beta, &'
    '        gamma, delta)'
    """
    out: List[str] = []
    for line in lines:
        if len(line) <= limit:
            out.append(line)
        else:
            out.extend(_wrap_one(line, limit))
    return out


def write_fortran(
    out_path: str,
    lines: Sequence[str],
    logger: Optional[logging.Logger] = None,
) -> str:
    """Wrap *lines* to the free-form limit and write them to *out_path*.

    The write itself is :func:`~metadata.parse_tools.open_if_changed`, so an
    unchanged file keeps its mtime.

    Parameters
    ----------
    out_path : str
        Path of the generated Fortran file.
    lines : sequence of str
        Source lines, without trailing newlines.
    logger : logging.Logger, optional
        Passed through to the write helper.

    Returns
    -------
    str
        *out_path*, for the caller to return on.
    """
    wrapped = wrap_fortran_lines(lines)
    with open_if_changed(out_path, logger=logger) as fh:
        fh.write('\n'.join(wrapped) + '\n')
    return out_path


########################################################################
# Internals
########################################################################


def _wrap_one(line: str, limit: int) -> List[str]:
    """Return the continuation block for one over-long *line*."""
    indent = line[:len(line) - len(line.lstrip())]
    code, comment = _split_comment(line)
    code = code.rstrip()
    # A statement that was already a continuation keeps its ``&``: strip it
    # for the wrapping and put it back on the final line.
    trailing_amp = code.endswith('&')
    if trailing_amp:
        code = code[:-1].rstrip()

    out: List[str] = []
    if comment:
        out.extend(_wrap_comment(indent, comment, limit))
    if not code:
        return out
    out.extend(_wrap_code(indent, code, limit, trailing_amp))
    return out


def _split_comment(line: str) -> Tuple[str, str]:
    """Split *line* at the first ``!`` outside a character literal.

    Returns ``(code, comment)``; *comment* keeps its ``!`` and is empty
    when the line carries no comment.

    Examples
    --------
    >>> _split_comment("  x = 1  ! why")
    ('  x = 1  ', '! why')
    >>> _split_comment("  msg = 'not ! a comment'")
    ("  msg = 'not ! a comment'", '')
    """
    quote = None
    idx = 0
    while idx < len(line):
        char = line[idx]
        if quote is not None:
            if char == quote:
                if line[idx + 1:idx + 2] == quote:
                    idx += 2  # doubled delimiter inside the literal
                    continue
                quote = None
        elif char in ("'", '"'):
            quote = char
        elif char == '!':
            return line[:idx], line[idx:]
        idx += 1
    return line, ''


def _wrap_comment(indent: str, comment: str, limit: int) -> List[str]:
    """Return *comment* as one or more full-line comments at *indent*."""
    words = comment.lstrip('!').split()
    lines: List[str] = []
    current = ''
    for word in words:
        candidate = '{} {}'.format(current, word) if current else word
        if current and len(indent) + 2 + len(candidate) > limit:
            lines.append('{}! {}'.format(indent, current))
            current = word
        else:
            current = candidate
    lines.append('{}! {}'.format(indent, current) if current
                 else '{}!'.format(indent))
    return lines


def _wrap_code(
    indent: str,
    code: str,
    limit: int,
    trailing_amp: bool,
) -> List[str]:
    """Return the finished continuation lines for one statement."""
    logical_if = _logical_if_split(code)
    if logical_if is not None and len(logical_if[0]) + 2 <= limit:
        condition, action = logical_if
        cont = indent + ' ' * _CODE_CONT_INDENT
        rows = [(condition, False)]
        rows.extend(_pack(cont, _comma_chunks(cont + action), limit - 2))
        rows = _break_long_rows(rows, cont, limit)
        return _add_continuations(rows, trailing_amp)

    only = _ONLY_RE.search(code)
    if _USE_RE.match(code) and only is not None:
        cont = indent + ' ' * _USE_CONT_INDENT
        head = code[:only.end()].rstrip()
        rows = [(head, False)]
        rows.extend((cont + chunk.rstrip(), False)
                    for chunk in _comma_chunks(code[only.end():]))
    else:
        cont = indent + ' ' * _CODE_CONT_INDENT
        rows = _pack(cont, _comma_chunks(code), limit - 2)

    rows = _break_long_rows(rows, cont, limit)
    return _add_continuations(rows, trailing_amp)


def _logical_if_split(code: str) -> Optional[Tuple[str, str]]:
    """Split ``if (<cond>) <stmt>`` into its condition and its action.

    Examples
    --------
    >>> _logical_if_split('  if (allocated(x)) deallocate(x)')
    ('  if (allocated(x))', 'deallocate(x)')
    >>> _logical_if_split('  if (x > 1) then') is None
    True
    >>> _logical_if_split('  call sub(a)') is None
    True
    """
    opening = _IF_RE.match(code)
    if opening is None:
        return None
    closing = _matching_paren(code, opening.end() - 1)
    if closing is None:
        return None
    action = code[closing + 1:].strip()
    if not action or action.lower() == 'then' or action.lower().startswith('then '):
        return None
    return code[:closing + 1], action


def _matching_paren(code: str, opening: int) -> Optional[int]:
    """Return the index closing the parenthesis at *opening*, or ``None``."""
    depth = 0
    quote = None
    idx = opening
    while idx < len(code):
        char = code[idx]
        if quote is not None:
            if char == quote:
                if code[idx + 1:idx + 2] == quote:
                    idx += 2
                    continue
                quote = None
        elif char in ("'", '"'):
            quote = char
        elif char == '(':
            depth += 1
        elif char == ')':
            depth -= 1
            if depth == 0:
                return idx
        idx += 1
    return None


def _comma_chunks(code: str) -> List[str]:
    """Split *code* after every comma outside a character literal.

    Each chunk keeps its comma and the blanks that followed it, so
    concatenating the chunks reproduces *code* exactly.

    Examples
    --------
    >>> _comma_chunks('alpha, beta, gamma')
    ['alpha, ', 'beta, ', 'gamma']
    >>> _comma_chunks("f(a, 'x,y')")
    ['f(a, ', "'x,y')"]
    """
    chunks: List[str] = []
    start = 0
    quote = None
    idx = 0
    while idx < len(code):
        char = code[idx]
        if quote is not None:
            if char == quote:
                if code[idx + 1:idx + 2] == quote:
                    idx += 2
                    continue
                quote = None
        elif char in ("'", '"'):
            quote = char
        elif char == ',':
            end = idx + 1
            while end < len(code) and code[end] in ' \t':
                end += 1
            chunks.append(code[start:end])
            start = end
            idx = end
            continue
        idx += 1
    if start < len(code):
        chunks.append(code[start:])
    return chunks


def _pack(
    cont: str,
    chunks: Sequence[str],
    budget: int,
) -> List[Tuple[str, bool]]:
    """Greedily fill lines of at most *budget* columns with *chunks*."""
    rows: List[Tuple[str, bool]] = []
    current = ''
    placed = False
    for chunk in chunks:
        if placed and len((current + chunk).rstrip()) > budget:
            rows.append((current.rstrip(), False))
            current = cont + chunk
        else:
            current = current + chunk
        placed = True
    rows.append((current.rstrip(), False))
    return rows


def _break_long_rows(
    rows: Sequence[Tuple[str, bool]],
    cont: str,
    limit: int,
) -> List[Tuple[str, bool]]:
    """Break rows still past the limit, in the literal if one overruns."""
    out: List[Tuple[str, bool]] = []
    for text, tight in rows:
        # A row ending in a tight ``&`` needs one column for it; one that
        # takes a ``' &'`` needs two. Assume two throughout.
        if len(text) <= limit - 2:
            out.append((text, tight))
        elif _literal_at(text, limit - 2)[0] is not None:
            out.extend(_literal_rows(text, cont, limit, tight))
        else:
            out.extend(_hard_rows(text, cont, limit, tight))
    return out


def _literal_rows(
    text: str,
    cont: str,
    limit: int,
    tight: bool,
) -> List[Tuple[str, bool]]:
    """Return the rows for *text*, continuing the literal that overruns.

    The literal straddling the limit is cut into as many pieces as it takes.
    Every piece but the last ends with a tight ``&`` and the next opens with
    ``&``, so the literal resumes with the character right after it.
    Falls back to :func:`_hard_rows` when that cannot fit.
    """
    quote, open_at = _literal_at(text, limit - 2)
    close_at = _literal_end(text, open_at, quote)
    lead = text[:open_at + 1]                 # through the opening delimiter
    content = text[open_at + 1:close_at]      # doubled delimiters intact
    trailer = text[close_at:]                 # closing delimiter and the rest

    rows: List[Tuple[str, bool]] = []
    while True:
        if len(lead) + len(content) + len(trailer) <= limit - 2:
            rows.append((lead + content + trailer, tight))
            return rows
        room = limit - 1 - len(lead)
        cut = _atom_boundary(content, min(room, len(content) - 1), quote)
        if cut < 1:
            return _hard_rows(text, cont, limit, tight)
        rows.append((lead + content[:cut], True))
        content = content[cut:]
        lead = cont + '&'


def _hard_rows(
    text: str,
    cont: str,
    limit: int,
    tight: bool,
) -> List[Tuple[str, bool]]:
    """Break *text* after a blank or before a ``%`` outside literals,
    failing that mid-token with ``&`` on both sides.

    >>> _hard_rows('  x = abcdefghijkl', '    ', 12, False)
    [('  x =', False), ('    abcdefg', True), ('    &hijkl', False)]
    """
    # Too deep an indent could stop progress.
    if len(cont) > limit // 2:
        cont = ''
    inside = _literal_mask(text)
    rows: List[Tuple[str, bool]] = []
    prefix = ''
    start = 0
    while len(prefix) + len(text) - start > limit - 2:
        last = start + limit - 2 - len(prefix)
        cut = _soft_cut(text, inside, start, last)
        if cut is not None:
            rows.append(((prefix + text[start:cut]).rstrip(), False))
            start = cut
            while text[start] == ' ':
                start += 1
            prefix = cont
        else:
            cut = last + 1
            # Don't split a doubled quote.
            if (inside[cut - 1] and text[cut - 1] in ("'", '"')
                    and text[cut] == text[cut - 1]):
                cut -= 1
            rows.append((prefix + text[start:cut], True))
            start = cut
            prefix = cont + '&'
    rows.append((prefix + text[start:], tight))
    return rows


def _literal_mask(text: str) -> List[bool]:
    """Per character of *text*: inside a literal, delimiters included?"""
    mask: List[bool] = []
    quote = None
    idx = 0
    while idx < len(text):
        char = text[idx]
        if quote is not None:
            if char == quote and text[idx + 1:idx + 2] == quote:
                mask += [True, True]
                idx += 2
                continue
            mask.append(True)
            if char == quote:
                quote = None
        else:
            if char in ("'", '"'):
                quote = char
            mask.append(quote is not None)
        idx += 1
    return mask


def _soft_cut(
    text: str,
    inside: Sequence[bool],
    start: int,
    last: int,
) -> Optional[int]:
    """Last index in ``(start, last]`` after a blank or before a ``%``,
    outside literals, or ``None``."""
    for cut in range(min(last, len(text) - 1), start, -1):
        if inside[cut - 1] or inside[cut]:
            continue
        if text[cut - 1] != ' ' and text[cut] != '%':
            continue
        if text[start:cut].strip():
            return cut
    return None


def _literal_end(text: str, open_at: int, quote: str) -> int:
    """Return the index of the delimiter closing the literal at *open_at*."""
    idx = open_at + 1
    while idx < len(text):
        if text[idx] == quote:
            if text[idx + 1:idx + 2] == quote:
                idx += 2
                continue
            return idx
        idx += 1
    return len(text)


def _literal_at(text: str, column: int) -> Tuple[Optional[str], int]:
    """Return the delimiter and start index of the literal open at *column*.

    ``(None, -1)`` when *column* is not inside a character literal.
    """
    quote = None
    open_at = -1
    idx = 0
    while idx < len(text):
        char = text[idx]
        if quote is not None:
            if char == quote:
                if text[idx + 1:idx + 2] == quote:
                    idx += 2
                    continue
                if idx >= column:
                    return quote, open_at
                quote = None
                open_at = -1
        elif char in ("'", '"'):
            quote = char
            open_at = idx
        if quote is not None and idx >= column:
            return quote, open_at
        idx += 1
    return (quote, open_at) if quote is not None else (None, -1)


def _atom_boundary(content: str, cut: int, quote: str) -> int:
    """Return the largest safe split index in *content* at or below *cut*.

    A doubled delimiter (``''`` inside a ``'``-quoted literal) is one
    character of content and must not be split down the middle.  A split
    straight after a blank is preferred.

    Examples
    --------
    >>> _atom_boundary('one two three', 9, "'")
    8
    >>> _atom_boundary("a''b", 2, "'")
    1
    """
    stops: List[int] = []
    idx = 0
    while idx < cut:
        if content[idx] == quote and content[idx + 1:idx + 2] == quote:
            idx += 2
        else:
            idx += 1
        if idx <= cut:
            stops.append(idx)
    if not stops:
        return 0
    for stop in reversed(stops):
        if content[stop - 1] == ' ':
            return stop
    return stops[-1]


def _add_continuations(
    rows: Sequence[Tuple[str, bool]],
    trailing_amp: bool,
) -> List[str]:
    """Place the continuation markers on a finished set of rows."""
    out: List[str] = []
    for index, (text, tight) in enumerate(rows):
        last = index == len(rows) - 1
        if tight:
            # The literal is still open: the ``&`` has to hug the text.
            out.append(text if text.endswith('&') else text + '&')
        elif last and not trailing_amp:
            out.append(text)
        else:
            out.append(text + ' &')
    return out
