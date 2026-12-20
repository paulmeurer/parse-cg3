"""Minimal ctypes binding to the VISL CG-3 library (libcg3).

Only what disambiguation needs; it is independent of the language, so a
Georgian port can use it too.  The library is not reentrant, so all calls
that run a grammar go through one lock (+disambiguate-lock+ in Lisp).
"""

import ctypes
import ctypes.util
import os
import threading

TRACE = 1 << 7  # applicator flag: record which rules touched a reading

# CG-3's internal rule type numbers, as in rule-name (cg3-disambiguate.lisp)
_RULE_NAMES = {15: "add", 16: "map", 17: "replace", 18: "select", 19: "remove",
               20: "iff", 21: "append", 22: "substitute",
               28: "remvariable", 29: "setvariable", 32: "setparent",
               33: "setchild", 35: "setrelation", 45: "remcohort",
               47: "unmap", 48: "copy", 50: "addcohort", 60: "protect",
               64: "with"}

lock = threading.RLock()
_lib = None

_P = ctypes.c_void_p
_U32 = ctypes.c_uint32
_SIZE = ctypes.c_size_t
_STR = ctypes.c_char_p

_PROTOTYPES = {
    "cg3_init": (ctypes.c_int, [_P, _P, _P]),
    "cg3_grammar_load": (_P, [_STR]),
    "cg3_grammar_free": (None, [_P]),
    "cg3_applicator_create": (_P, [_P]),
    "cg3_applicator_setflags": (None, [_P, _U32]),
    "cg3_applicator_free": (None, [_P]),
    "cg3_sentence_new": (_P, [_P]),
    "cg3_sentence_free": (None, [_P]),
    "cg3_sentence_runrules": (None, [_P, _P]),
    "cg3_sentence_addcohort": (None, [_P, _P]),
    "cg3_sentence_numcohorts": (_SIZE, [_P]),
    "cg3_sentence_getcohort": (_P, [_P, _SIZE]),
    "cg3_cohort_create": (_P, [_P]),
    "cg3_cohort_setwordform": (None, [_P, _P]),
    "cg3_cohort_getwordform": (_P, [_P]),
    "cg3_cohort_getdependency": (None, [_P, ctypes.POINTER(_U32),
                                        ctypes.POINTER(_U32)]),
    "cg3_cohort_addreading": (None, [_P, _P]),
    "cg3_cohort_numreadings": (_SIZE, [_P]),
    "cg3_cohort_getreading": (_P, [_P, _SIZE]),
    "cg3_cohort_numdelreadings": (_SIZE, [_P]),
    "cg3_cohort_getdelreading": (_P, [_P, _SIZE]),
    "cg3_reading_create": (_P, [_P]),
    "cg3_reading_addtag": (ctypes.c_int, [_P, _P]),
    "cg3_reading_numtags": (_SIZE, [_P]),
    "cg3_reading_gettag": (_P, [_P, _SIZE]),
    "cg3_reading_numtraces": (_SIZE, [_P]),
    "cg3_reading_gettrace": (_U32, [_P, _SIZE]),
    "cg3_reading_gettrace_ruletype": (_SIZE, [_P, _SIZE]),
    "cg3_tag_create_u8": (_P, [_P, _STR]),
    "cg3_tag_gettext_u8": (_STR, [_P]),
}


def _load_libcg3():
    candidates = [os.environ.get("LIBCG3"), ctypes.util.find_library("cg3"),
                  "/usr/local/lib64/libcg3.so", "/usr/local/lib/libcg3.so"]
    for name in filter(None, candidates):
        try:
            lib = ctypes.CDLL(name)
            break
        except OSError:
            continue
    else:
        raise OSError("libcg3 not found; set LIBCG3 to its path")
    for name, (restype, argtypes) in _PROTOTYPES.items():
        function = getattr(lib, name)
        function.restype = restype
        function.argtypes = argtypes
    libc = ctypes.CDLL(None)
    libc.fdopen.restype = _P
    libc.fdopen.argtypes = [ctypes.c_int, _STR]
    # CG-3's messages go to stderr, so that stdout stays clean
    errors = libc.fdopen(2, b"w")
    if not lib.cg3_init(libc.fdopen(0, b"r"), errors, errors):
        raise OSError("cg3_init failed")
    return lib


def _signed(value):
    return value - (1 << 32) if value >= 1 << 31 else value


class Grammar:
    """A loaded grammar with its applicator.

    The applicator is kept for one whole text, because CG-3 numbers the
    cohorts (and hence the dependency ids) across its sentences.
    """

    def __init__(self, path):
        global _lib
        with lock:
            if _lib is None:
                _lib = _load_libcg3()
            if not os.path.isfile(path):
                raise FileNotFoundError(path)
            self._grammar = _lib.cg3_grammar_load(os.fsencode(str(path)))
        if not self._grammar:
            raise OSError("could not load grammar %s" % path)

    def applicator(self):
        return Applicator(self._grammar)


class Applicator:
    def __init__(self, grammar):
        self.handle = _lib.cg3_applicator_create(grammar)
        _lib.cg3_applicator_setflags(self.handle, TRACE)

    def __enter__(self):
        return self

    def __exit__(self, *exc):
        _lib.cg3_applicator_free(self.handle)

    def sentence(self):
        return Sentence(self.handle)


class Sentence:
    def __init__(self, applicator):
        self._applicator = applicator
        self.handle = _lib.cg3_sentence_new(applicator)

    def __enter__(self):
        return self

    def __exit__(self, *exc):
        _lib.cg3_sentence_free(self.handle)

    def _tag(self, text):
        return _lib.cg3_tag_create_u8(self._applicator, text.encode("utf-8"))

    def add_cohort(self, wordform, readings):
        """readings: one list of tag strings (baseform first) per reading."""
        cohort = _lib.cg3_cohort_create(self.handle)
        _lib.cg3_cohort_setwordform(cohort, self._tag('"<%s>"' % wordform))
        for tags in readings:
            reading = _lib.cg3_reading_create(cohort)
            for tag in tags:
                _lib.cg3_reading_addtag(reading, self._tag(tag))
            _lib.cg3_cohort_addreading(cohort, reading)
        _lib.cg3_sentence_addcohort(self.handle, cohort)

    def run(self):
        _lib.cg3_sentence_runrules(self._applicator, self.handle)

    def __len__(self):
        return _lib.cg3_sentence_numcohorts(self.handle)

    def __getitem__(self, index):
        if not 0 <= index < len(self):
            raise IndexError(index)
        return Cohort(_lib.cg3_sentence_getcohort(self.handle, index))


class Cohort:
    def __init__(self, handle):
        self.handle = handle

    @property
    def wordform(self):
        """Including the "<...>" frame."""
        tag = _lib.cg3_cohort_getwordform(self.handle)
        return _lib.cg3_tag_gettext_u8(tag).decode("utf-8")

    def readings(self):
        return [Reading(_lib.cg3_cohort_getreading(self.handle, i))
                for i in range(_lib.cg3_cohort_numreadings(self.handle))]

    def deleted_readings(self):
        return [Reading(_lib.cg3_cohort_getdelreading(self.handle, i))
                for i in range(_lib.cg3_cohort_numdelreadings(self.handle))]

    def dependency(self):
        """(self, parent) as signed ids; parent is -1 if unattached."""
        own, parent = _U32(), _U32()
        _lib.cg3_cohort_getdependency(self.handle, ctypes.byref(own),
                                      ctypes.byref(parent))
        return _signed(own.value), _signed(parent.value)


class Reading:
    def __init__(self, handle):
        self.handle = handle

    def tags(self):
        """Wordform, baseform, then the remaining tags."""
        return [_lib.cg3_tag_gettext_u8(
                    _lib.cg3_reading_gettag(self.handle, i)).decode("utf-8")
                for i in range(_lib.cg3_reading_numtags(self.handle))]

    def trace(self, discarded=False):
        """Rules that applied, as "type:line"; "; " marks a removed reading."""
        result = []
        for i in range(_lib.cg3_reading_numtraces(self.handle)):
            line = _lib.cg3_reading_gettrace(self.handle, i)
            kind = _lib.cg3_reading_gettrace_ruletype(self.handle, i)
            result.append("%s%s:%d" % ("; " if discarded else "",
                                       _RULE_NAMES.get(kind, kind), line))
        return result
