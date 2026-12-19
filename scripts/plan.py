#!/usr/bin/env python3
"""Makes the plan of a bootstrap: which version of which package AIHC is
built from, from source files alone.

usage: plan.py [--full] > plan.tsv

The inputs are the .cabal files of vendor/aihc (its project, bin/aihc and
its core libraries) and those of Hackage, from AIHC's mirror of Hackage,
which AIHC's own planner asks too. No compiled planner takes part.

The choices are those of AIHC's own `aihc plan` (aihc-package-plan), run
in vendor/aihc as

    aihc plan bin/aihc --executable aihc --project-file boot.project
      [--constraint 'aihc -hackage' --constraint 'aihc -pretty-ui']
      --constraint 'text ==2.1.4'

with boot.project its cabal.project less tests and aihc-tc's fuzz flag,
for apple-arm64 (osx, aarch64) and the GHC 9.12.4 that AIHC emulates:

- A package's dependencies are the build-depends of its library and of
  the sub-libraries it or another package uses; the root's also of its
  executable aihc. setup-depends, build-tools and pkgconfig-depends are not
  dependencies. Boot packages are named by AIHC's stand-ins (base is
  aihc-base) and have one version, that of the emulated GHC.
- The packages are decided one at a time: the root, then of the packages
  that something decided needs, the one with the fewest versions left,
  then by name. A package takes its newest version that is allowed (by
  the constraints and by what the packages decided before it ask for) and
  whose dependencies can all be met, deprecated versions last. A Hackage
  package's .cabal file is its newest revision.
- An automatic flag that guards build-depends takes its default value,
  or the other one if a dependency of the default cannot be met. Every
  other flag takes its default or its constraint.

AIHC's planner is a full PubGrub solver; this one is not. When the newest
version of a package needs another version of a package that was decided
before it, the version decided before is ruled out and the plan starts
again. Any other conflict stops it, with the reason. Like AIHC's, the plan
is made from Hackage as it is now, so a new release on Hackage can change
it.

A line of the plan: name, version, kind (core, hackage or local), where
(the revision of a Hackage package's .cabal file, or a local package's
directory), the SHA-256 of a Hackage package's archive and of its .cabal
file, and the packages it needs. The lines are in AIHC's order: by name,
each after the packages it needs."""
import hashlib
import json
import os
import re
import sys
import urllib.error
import urllib.request

# AIHC's mirror of Hackage (aihc-hackage-fetch's Aihc.Hackage.Query).
HACKAGE = 'https://hackage.aihc.app/hackage/package/'

# The GHC that AIHC emulates, and its boot packages: name, AIHC's stand-in,
# version (aihc-hackage's Aihc.Hackage.Release).
GHC = (9, 12, 4)
BOOT = [('base', 'aihc-base', '4.21.2.0'),
        ('ghc-bignum', 'aihc-bignum', '1.3'),
        ('ghc-experimental', 'aihc-experimental', '9.1204.0'),
        ('ghc-heap', 'aihc-heap', '9.12.4'),
        ('ghc-internal', 'aihc-internal', '9.1204.0'),
        ('ghc-prim', 'aihc-prim', '0.13.0'),
        ('rts', 'aihc-rts', '1.0.2'),
        ('system-cxx-std-lib', 'system-cxx-std-lib', '1.0'),
        ('template-haskell', 'aihc-template-haskell', '2.23.0.0')]
ALIAS = {boot: standin for boot, standin, _ in BOOT}
CORE = {standin: version for _, standin, version in BOOT}
# Of these Hackage packages, only the version of the emulated GHC.
HACKAGE_PINNED = {'ghc-boot-th': '9.12.4'}
# Packages that AIHC cannot build.
UNSUPPORTED = ('ghc', 'ghci')
OS = 'osx'
ARCH = 'aarch64'
MAX_SEARCHED_FLAGS = 8


def fail(message):
    sys.exit('plan.py: ' + message)


# Versions and version ranges.

def version(text):
    return tuple(int(part) for part in text.split('.'))


def show(v):
    return '.'.join(str(part) for part in v)


def major_bound(v):
    return (v[0], 1) if len(v) == 1 else (v[0], v[1] + 1)


def wildcard_bound(v):
    return v[:-1] + (v[-1] + 1,)


TOKEN = re.compile(r'\s*(\|\||&&|\^>=|==|>=|<=|>|<|\(|\)|\{|\}|,|!|[A-Za-z0-9_.*+-]+)')


def tokens(text):
    text = text.strip()
    found, position = [], 0
    while position < len(text):
        match = TOKEN.match(text, position)
        if not match:
            fail('cannot read %r' % text)
        found.append(match.group(1))
        position = match.end()
        while position < len(text) and text[position].isspace():
            position += 1
    return found


class Parser:
    def __init__(self, text):
        self.items = tokens(text)
        self.position = 0

    def peek(self):
        return self.items[self.position] if self.position < len(self.items) else None

    def take(self, expected=None):
        item = self.peek()
        if item is None or (expected is not None and item != expected):
            fail('expected %r in %r' % (expected, ' '.join(self.items)))
        self.position += 1
        return item

    def done(self):
        return self.position == len(self.items)


# A range is a function of a version.
def range_of(text):
    if not text.strip():
        return lambda v: True
    parser = Parser(text)
    result = range_or(parser)
    if not parser.done():
        fail('cannot read the range %r' % text)
    return result


def range_or(parser):
    parts = [range_and(parser)]
    while parser.peek() == '||':
        parser.take()
        parts.append(range_and(parser))
    return lambda v: any(part(v) for part in parts)


def range_and(parser):
    parts = [range_atom(parser)]
    while parser.peek() == '&&':
        parser.take()
        parts.append(range_atom(parser))
    return lambda v: all(part(v) for part in parts)


def range_atom(parser):
    item = parser.take()
    if item == '(':
        inner = range_or(parser)
        parser.take(')')
        return inner
    if item.lower() in ('-any', 'any'):
        return lambda v: True
    if item.lower() in ('-none', 'none'):
        return lambda v: False
    if item not in ('==', '>=', '<=', '>', '<', '^>='):
        fail('cannot read the range at %r' % item)
    if parser.peek() == '{':
        parser.take()
        texts = [parser.take()]
        while parser.peek() == ',':
            parser.take()
            texts.append(parser.take())
        parser.take('}')
        parts = [simple_range(item, text) for text in texts]
        return lambda v: any(part(v) for part in parts)
    return simple_range(item, parser.take())


def simple_range(operator, text):
    if text.endswith('.*'):
        if operator != '==':
            fail('a wildcard after %s' % operator)
        low = version(text[:-2])
        high = wildcard_bound(low)
        return lambda v: low <= v < high
    bound = version(text)
    if operator == '==':
        return lambda v: v == bound
    if operator == '>=':
        return lambda v: v >= bound
    if operator == '<=':
        return lambda v: v <= bound
    if operator == '>':
        return lambda v: v > bound
    if operator == '<':
        return lambda v: v < bound
    high = major_bound(bound)
    return lambda v: bound <= v < high


# .cabal files.

class Node:
    """A part of a component: its fields, and its conditional parts."""

    def __init__(self):
        self.depends = []      # (name, sub-libraries or None, range text)
        self.buildable = None
        self.branches = []     # (condition, then Node, else Node or None)


class Package:
    def __init__(self):
        self.name = self.version = None
        self.spec = (1, 0)
        self.flags = {}        # name: (default, manual), in order
        self.library = None
        self.sublibraries = {}
        self.executables = {}


FIELD = re.compile(r'([A-Za-z0-9_-]+)\s*:(.*)$')


def lines_of(text):
    """The lines of a .cabal file as (indentation, text), without comments
    and blank lines."""
    found = []
    for line in text.replace('\r\n', '\n').replace('\t', '        ').split('\n'):
        stripped = line.strip()
        if not stripped or stripped.startswith('--'):
            continue
        found.append((len(line) - len(line.lstrip(' ')), stripped))
    return found


def blocks(lines):
    """Groups lines into (head, children): the children are the lines after
    the head that are indented more."""
    result, i = [], 0
    while i < len(lines):
        indent, text = lines[i]
        j = i + 1
        while j < len(lines) and lines[j][0] > indent:
            j += 1
        result.append((text, lines[i + 1:j]))
        i = j
    return result


def field(head):
    match = FIELD.match(head)
    if match and match.group(1).lower() not in ('if', 'elif', 'else'):
        return match.group(1).lower(), match.group(2).strip()
    return None


def field_value(head, children):
    return ' '.join([field(head)[1]] + [text for _, text in children]).strip()


def boolean(text):
    return text.strip().lower() in ('true', 'yes')


def split_top(text, separator=','):
    parts, depth, current = [], 0, ''
    for char in text:
        if char == '{':
            depth += 1
        elif char == '}':
            depth -= 1
        if char == separator and depth == 0:
            parts.append(current)
            current = ''
        else:
            current += char
    parts.append(current)
    return [part.strip() for part in parts if part.strip()]


DEPENDENCY = re.compile(r'([A-Za-z0-9-]+)(?::(\{[^}]*\}|[A-Za-z0-9-]+))?\s*(.*)$', re.S)


def dependencies(text):
    found = []
    for item in split_top(text):
        match = DEPENDENCY.match(item)
        if not match:
            fail('cannot read the dependency %r' % item)
        name, libraries, rest = match.groups()
        if libraries is not None:
            libraries = [lib.strip() for lib in libraries.strip('{}').split(',') if lib.strip()]
        found.append((name, libraries, rest.strip()))
    return found


def node_of(children, commons):
    node = Node()
    items = blocks(children)
    i = 0
    while i < len(items):
        head, inner = items[i]
        named = field(head)
        word = head.split(None, 1)[0].lower()
        if named:
            name = named[0]
            if name == 'build-depends':
                node.depends += dependencies(field_value(head, inner))
            elif name == 'buildable':
                value = boolean(field_value(head, inner))
                node.buildable = value if node.buildable is None else node.buildable and value
            elif name == 'import':
                for common in split_top(field_value(head, inner)):
                    if common not in commons:
                        fail('no common stanza %s' % common)
                    node.branches.append((('true',), commons[common], None))
            i += 1
        elif word == 'if':
            branch, i = conditional(items, i, commons)
            node.branches.append(branch)
        else:
            fail('cannot read %r' % head)
    return node


def conditional(items, i, commons):
    """An if, with its elifs and else, from items[i]."""
    head, inner = items[i]
    condition = condition_of(head.split(None, 1)[1])
    then = node_of(inner, commons)
    otherwise = None
    if i + 1 < len(items):
        next_head, next_inner = items[i + 1]
        word = next_head.split(None, 1)[0].lower()
        if word == 'else':
            otherwise = node_of(next_inner, commons)
            i += 1
        elif word == 'elif':
            branch, i = conditional(items, i + 1, commons)
            otherwise = Node()
            otherwise.branches.append(branch)
            return (condition, then, otherwise), i
    return (condition, then, otherwise), i + 1


CONDITION = re.compile(r'\s*(\|\||&&|!|\(|\)|[A-Za-z][A-Za-z0-9_-]*\s*\([^()]*\)|true|false|True|False)')


def condition_of(text):
    items, position = [], 0
    text = text.strip()
    while position < len(text):
        match = CONDITION.match(text, position)
        if not match:
            fail('cannot read the condition %r' % text)
        items.append(match.group(1).strip())
        position = match.end()
        while position < len(text) and text[position].isspace():
            position += 1
    parser = Parser('')
    parser.items = items
    result = condition_or(parser)
    if not parser.done():
        fail('cannot read the condition %r' % text)
    return result


def condition_or(parser):
    parts = [condition_and(parser)]
    while parser.peek() == '||':
        parser.take()
        parts.append(condition_and(parser))
    return ('or',) + tuple(parts) if len(parts) > 1 else parts[0]


def condition_and(parser):
    parts = [condition_not(parser)]
    while parser.peek() == '&&':
        parser.take()
        parts.append(condition_not(parser))
    return ('and',) + tuple(parts) if len(parts) > 1 else parts[0]


def condition_not(parser):
    item = parser.take()
    if item == '!':
        return ('not', condition_not(parser))
    if item == '(':
        inner = condition_or(parser)
        parser.take(')')
        return inner
    if item.lower() in ('true', 'false'):
        return (item.lower(),)
    match = re.match(r'([A-Za-z][A-Za-z0-9_-]*)\s*\((.*)\)$', item)
    if not match:
        fail('cannot read the condition at %r' % item)
    return (match.group(1).lower(), match.group(2).strip())


OS_ALIASES = {'darwin': 'osx', 'macos': 'osx', 'mingw32': 'windows', 'win32': 'windows',
              'cygwin32': 'windows', 'kfreebsdgnu': 'freebsd', 'solaris2': 'solaris'}


def holds(condition, flags):
    kind = condition[0]
    if kind == 'true':
        return True
    if kind == 'false':
        return False
    if kind == 'not':
        return not holds(condition[1], flags)
    if kind == 'and':
        return all(holds(part, flags) for part in condition[1:])
    if kind == 'or':
        return any(holds(part, flags) for part in condition[1:])
    argument = condition[1]
    if kind == 'flag':
        return flags.get(argument.lower(), False)
    if kind == 'os':
        name = argument.lower()
        return OS_ALIASES.get(name, name) == OS
    if kind == 'arch':
        return argument.lower() == ARCH
    if kind == 'impl':
        match = re.match(r'([A-Za-z][A-Za-z0-9_-]*)(.*)$', argument)
        if match.group(1).lower() != 'ghc':
            return False
        return range_of(match.group(2))(GHC)
    fail('unknown condition %s' % kind)


def flags_in(condition):
    if condition[0] == 'flag':
        return {condition[1].lower()}
    if condition[0] in ('not', 'and', 'or'):
        return set().union(*(flags_in(part) for part in condition[1:]))
    return set()


def parse_cabal(text):
    package = Package()
    items = blocks(lines_of(text))
    commons = {}
    sections = []
    for head, inner in items:
        named = field(head)
        if named:
            name, value = named[0], field_value(head, inner)
            if name == 'name':
                package.name = value
            elif name == 'version':
                package.version = version(value)
            elif name == 'cabal-version':
                package.spec = version(re.sub(r'^[>=^ ]*', '', value).split()[0])
            continue
        words = head.split()
        kind = words[0].lower()
        argument = words[1] if len(words) > 1 else None
        if kind == 'common':
            commons[argument] = node_of(inner, commons)
        else:
            sections.append((kind, argument, inner))
    for kind, argument, inner in sections:
        if kind == 'flag':
            values = {f[0]: f[1] for f in (field(h) for h, _ in blocks(inner)) if f}
            package.flags[argument.lower()] = (boolean(values.get('default', 'True')),
                                               boolean(values.get('manual', 'False')))
        elif kind == 'library':
            node = node_of(inner, commons)
            if argument is None or argument == package.name:
                package.library = node
            else:
                package.sublibraries[argument] = node
        elif kind == 'executable':
            package.executables[argument] = node_of(inner, commons)
    return package


def merged(node, flags):
    """The build-depends and buildable of a component under the flags."""
    depends, buildable = list(node.depends), node.buildable
    for condition, then, otherwise in node.branches:
        chosen = then if holds(condition, flags) else otherwise
        if chosen is None:
            continue
        more, value = merged(chosen, flags)
        depends += more
        if value is not None:
            buildable = value if buildable is None else buildable and value
    return depends, buildable


def guarding_flags(node):
    """The flags in conditions over parts that have build-depends."""
    found = []
    for condition, then, otherwise in node.branches:
        if has_depends(then) or (otherwise is not None and has_depends(otherwise)):
            found += sorted(flags_in(condition))
        found += guarding_flags(then)
        if otherwise is not None:
            found += guarding_flags(otherwise)
    return found


def has_depends(node):
    return bool(node.depends) or any(
        has_depends(then) or (otherwise is not None and has_depends(otherwise))
        for _, then, otherwise in node.branches)


# Hackage.

def get(url):
    request = urllib.request.Request(url, headers={'User-Agent': 'aihc-bootstrap'})
    try:
        with urllib.request.urlopen(request) as response:
            return response.read()
    except urllib.error.HTTPError as error:
        if error.code == 404:
            return None
        raise


REVISION = re.compile(rb'^[ \t]*x-revision[ \t]*:[ \t]*([0-9]+)', re.I | re.M)


class Hackage:
    """What AIHC's planner asks Hackage: the versions of a package, which
    of them are deprecated, the newest revision of a release's .cabal file,
    and here also the SHA-256 of its archive."""

    def __init__(self):
        self.listed = {}
        # What was fetched of each release, for scripts/fetch-sources.py.
        self.archives = {}
        self.cabal_files = {}

    def versions_of(self, name):
        if name not in self.listed:
            data = get(HACKAGE + name + '.json')
            self.listed[name] = json.loads(data) if data else {}
        return self.listed[name]

    def versions(self, name):
        return sorted(version(v) for v in self.versions_of(name))

    def deprecated(self, name):
        listed = self.versions_of(name)
        return lambda v: listed.get(show(v)) == 'deprecated'

    def cabal_file(self, name, v):
        """The newest revision of the .cabal file, and its number."""
        release = '%s-%s' % (name, show(v))
        text = get('%s%s/%s.cabal' % (HACKAGE, release, name))
        if text is None:
            fail('Hackage has no .cabal file of ' + release)
        self.cabal_files[release] = text
        match = REVISION.search(text)
        return text, int(match.group(1)) if match else 0

    def archive_sha256(self, name, v):
        release = '%s-%s' % (name, show(v))
        data = get('%s%s/%s.tar.gz' % (HACKAGE, release, release))
        if data is None:
            fail('Hackage has no archive of ' + release)
        self.archives[release] = data
        return hashlib.sha256(data).hexdigest()


# The plan.

class Restart(Exception):
    pass


class Candidate:
    def __init__(self, name, v, kind, where, package, deprecated=False):
        self.name, self.version, self.kind, self.where = name, v, kind, where
        self.package, self.deprecated = package, deprecated


class Planner:
    def __init__(self, root, hackage, constraints):
        self.root = root
        self.hackage = hackage
        self.aihc = os.path.dirname(os.path.dirname(root))
        self.projects = project_packages(self.aihc + '/cabal.project')
        self.ranges = {}       # name: [range text] from the constraints
        self.flag_constraints = {}
        for name, flags in project_flags(self.aihc + '/cabal.project'):
            self.flag_constraints.setdefault(name, {}).update(flags)
        for text in project_constraints(self.aihc + '/cabal.project') + constraints:
            self.constrain(text)
        self.cache = {}

    def constrain(self, text):
        words = text.split()
        name = ALIAS.get(words[0], words[0])
        if len(words) > 1 and all(re.match(r'^[+-].+', w) for w in words[1:]):
            for word in words[1:]:
                self.flag_constraints.setdefault(name, {})[word[1:].lower()] = word[0] == '+'
        else:
            self.ranges.setdefault(name, []).append(text[len(words[0]):])

    def candidates(self, name):
        if name in self.cache:
            return self.cache[name]
        found = []
        if name == 'aihc':
            package = parse_cabal(open(self.root + '/aihc.cabal').read())
            found = [Candidate(name, package.version, 'local', self.root, package)]
        elif name in CORE:
            path = '%s/core-libs/%s/%s.cabal' % (self.aihc, name, name)
            package = parse_cabal(open(path).read())
            found = [Candidate(name, version(CORE[name]), 'core', '', package)]
        elif name in self.projects:
            directory = self.projects[name]
            package = parse_cabal(open('%s/%s.cabal' % (directory, name)).read())
            found = [Candidate(name, package.version, 'local', directory, package)]
        elif name not in UNSUPPORTED:
            deprecated = self.hackage.deprecated(name)
            for v in self.hackage.versions(name):
                if name in HACKAGE_PINNED and v != version(HACKAGE_PINNED[name]):
                    continue
                found.append(Candidate(name, v, 'hackage', None, None, deprecated(v)))
        for text in self.ranges.get(name, []):
            allowed = range_of(text)
            found = [c for c in found if allowed(c.version)]
        self.cache[name] = found
        return found

    def package_of(self, candidate):
        if candidate.package is None:
            text, revision = self.hackage.cabal_file(candidate.name, candidate.version)
            candidate.package = parse_cabal(text.decode('utf-8', 'replace'))
            candidate.where = str(revision)
            candidate.cabal_bytes = text
        return candidate.package

    def components(self, candidate, flags, demanded):
        """The components whose build-depends count, as nodes."""
        package = self.package_of(candidate)
        is_root = candidate.name == 'aihc'
        own = set(demanded)
        starts = []
        if package.library is not None:
            starts.append(package.library)
        starts += list(package.executables.values())
        if package.library is None and not package.executables:
            own |= set(package.sublibraries)
        pending = list(starts) + [package.sublibraries[lib] for lib in own
                                  if lib in package.sublibraries]
        seen = set(own)
        while pending:
            node = pending.pop()
            depends, buildable = merged(node, flags)
            if buildable is False:
                continue
            for name, libraries in self.own_libraries(package, depends):
                for lib in libraries:
                    if lib not in seen and lib in package.sublibraries:
                        seen.add(lib)
                        pending.append(package.sublibraries[lib])
        nodes = []
        if package.library is not None:
            nodes.append(package.library)
        nodes += [package.sublibraries[lib] for lib in sorted(seen) if lib in package.sublibraries]
        if is_root:
            nodes.append(package.executables['aihc'])
        return package, nodes

    def own_libraries(self, package, depends):
        for name, libraries, _ in depends:
            if name == package.name and libraries:
                yield name, [lib for lib in libraries if lib != package.name]
            elif package.spec < (3, 4) and name in package.sublibraries and libraries is None:
                yield package.name, [name]

    def flags_for(self, package, name, searched_values):
        flags = {flag: default for flag, (default, _) in package.flags.items()}
        if name == 'atomic-counter':
            flags['no-cmm'] = True
        flags.update(self.flag_constraints.get(name, {}))
        flags.update(searched_values)
        return flags

    def searched(self, candidate, demanded):
        package = self.package_of(candidate)
        fixed = self.flag_constraints.get(candidate.name, {})
        defaults = self.flags_for(package, candidate.name, {})
        _, nodes = self.components(candidate, defaults, demanded)
        order = []
        for node in nodes:
            for flag in guarding_flags(node):
                if flag in package.flags and not package.flags[flag][1] and flag not in fixed \
                        and flag not in order:
                    order.append(flag)
        declared = [flag for flag in package.flags if flag in order]
        return declared[:MAX_SEARCHED_FLAGS]

    def dependencies(self, candidate, flags, demanded):
        """The packages a candidate needs under the flags: name: [(range,
        sub-libraries)], and whether its library can be built."""
        package, nodes = self.components(candidate, flags, demanded)
        needs = {}
        buildable = True
        for i, node in enumerate(nodes):
            depends, can = merged(node, flags)
            if can is False:
                if i == 0 and package.library is not None and candidate.name != 'aihc':
                    buildable = False
                continue
            for name, libraries, text in depends:
                if package.spec < (3, 4) and name in package.sublibraries and libraries is None:
                    continue
                resolved = ALIAS.get(name, name)
                if resolved == ALIAS.get(package.name, package.name):
                    continue
                if name == 'ghc-prim':
                    text = ''
                needs.setdefault(resolved, []).append((text, libraries))
        return needs, buildable

    def possible(self, name, texts, decided):
        ranges = [range_of(text) for text in texts]
        if name in decided:
            return all(r(decided[name].version) for r in ranges)
        return any(all(r(c.version) for r in ranges) for c in self.allowed(name))

    def allowed(self, name):
        return [c for c in self.candidates(name)
                if all(range_of(text)(c.version) for text in self.asked.get(name, []))]

    def solve(self, demanded_all):
        self.asked = {}
        decided = {}
        flags_of = {}
        needs_of = {}
        pending = ['aihc', 'aihc-prim']
        while pending:
            if 'aihc' in pending:
                name = 'aihc'
            else:
                name = min(pending, key=lambda n: (len(self.allowed(n)), n))
            pending.remove(name)
            demanded = demanded_all.get(name, set())
            choices = self.allowed(name)
            ordered = sorted([c for c in choices if not c.deprecated], key=lambda c: c.version,
                             reverse=True) + \
                sorted([c for c in choices if c.deprecated], key=lambda c: c.version,
                       reverse=True)
            chosen = None
            for candidate in ordered:
                result = self.try_candidate(candidate, demanded, decided)
                if result is not None:
                    chosen = candidate
                    flags_of[name], needs_of[name] = result
                    break
            if chosen is None and ordered:
                # The newest version needs another version of a package
                # that was decided before: rule that version out and start
                # again.
                clash = self.clashes(ordered[0], demanded, decided)
                if clash:
                    raise Restart(clash)
            if chosen is None:
                fail('no version of %s can be used (asked for: %s)'
                     % (name, ' && '.join(t.strip() or 'any' for t in self.asked.get(name, []))
                        or 'any'))
            decided[name] = chosen
            for dependency, items in needs_of[name].items():
                self.asked.setdefault(dependency, []).extend(text for text, _ in items)
                if dependency in decided:
                    if not self.possible(dependency, [t for t, _ in items], decided):
                        fail('%s needs %s %s, but %s was chosen'
                             % (name, dependency, items, show(decided[dependency].version)))
                elif dependency not in pending:
                    pending.append(dependency)
        return decided, flags_of, needs_of

    def try_candidate(self, candidate, demanded, decided):
        package = self.package_of(candidate)
        searched = self.searched(candidate, demanded)
        values = {flag: self.flags_for(package, candidate.name, {})[flag] for flag in searched}
        # The dependencies under no searched flag must be possible.
        everywhere = None
        for bits in range(2 ** len(searched)):
            assignment = {flag: bool(bits >> i & 1) for i, flag in enumerate(searched)}
            needs, _ = self.dependencies(candidate, self.flags_for(package, candidate.name,
                                                                    assignment), demanded)
            items = {(n, t) for n, entries in needs.items() for t, _ in entries}
            everywhere = items if everywhere is None else everywhere & items
        for name, text in sorted(everywhere or ()):
            if not self.possible(name, [text], decided):
                return None
        flags = self.flags_for(package, candidate.name, values)
        needs, buildable = self.dependencies(candidate, flags, demanded)
        if not buildable and not searched:
            return None
        for flag in searched:
            if self.all_possible(needs, decided) and buildable:
                break
            other = dict(values, **{flag: not values[flag]})
            other_flags = self.flags_for(package, candidate.name, other)
            other_needs, other_buildable = self.dependencies(candidate, other_flags, demanded)
            if self.all_possible(other_needs, decided) and other_buildable:
                values, flags, needs, buildable = other, other_flags, other_needs, other_buildable
        if not (self.all_possible(needs, decided) and buildable):
            fail('the flags of %s-%s cannot be chosen' % (candidate.name, show(candidate.version)))
        return flags, needs

    def clashes(self, candidate, demanded, decided):
        package = self.package_of(candidate)
        flags = self.flags_for(package, candidate.name, {})
        needs, _ = self.dependencies(candidate, flags, demanded)
        return [(name, decided[name].version) for name, items in sorted(needs.items())
                if name in decided and not self.possible(name, [t for t, _ in items], decided)]

    def all_possible(self, needs, decided):
        return all(self.possible(name, [t for t, _ in items], decided)
                   for name, items in needs.items())

    def plan(self):
        demanded = {}
        while True:
            try:
                decided, flags_of, needs_of = self.solve(demanded)
            except Restart as restart:
                for name, v in restart.args[0]:
                    print('ruling out %s-%s' % (name, show(v)), file=sys.stderr)
                    self.cache[name] = [c for c in self.cache[name] if c.version != v]
                continue
            more = False
            for name, needs in needs_of.items():
                for dependency, items in needs.items():
                    for _, libraries in items:
                        for lib in libraries or []:
                            if lib != dependency and lib not in demanded.get(dependency, set()):
                                demanded.setdefault(dependency, set()).add(lib)
                                more = True
            if not more:
                return decided, needs_of


def project_lines(path):
    text = open(path).read()
    return blocks(lines_of(text))


def project_packages(path):
    directory = os.path.dirname(path)
    found = {}
    for head, inner in project_lines(path):
        named = field(head)
        if named and named[0] == 'packages':
            for entry in split_top(field_value(head, inner).replace(' ', ',')):
                full = os.path.realpath(os.path.join(directory, entry))
                cabal = [f for f in os.listdir(full) if f.endswith('.cabal')]
                found[cabal[0][:-len('.cabal')]] = full
    return found


def project_constraints(path):
    found = []
    for head, inner in project_lines(path):
        named = field(head)
        if named and named[0] == 'constraints':
            for item in split_top(field_value(head, inner)):
                item = re.sub(r'^any\.', '', item)
                if ':' in item or item.startswith('setup.'):
                    continue
                found.append(item)
    return found


def project_flags(path):
    found = []
    for head, inner in project_lines(path):
        words = head.split()
        if words[0].lower() == 'package' and len(words) == 2 and words[1] != '*':
            for h, i in blocks(inner):
                named = field(h)
                if named and named[0] == 'flags':
                    flags = {}
                    for word in field_value(h, i).split():
                        if word[0] in '+-':
                            flags[word[1:].lower()] = word[0] == '+'
                        else:
                            flags[word.lower()] = True
                    found.append((ALIAS.get(words[1], words[1]), flags))
    return found


def make_plan(full, hackage):
    """The lines of the plan, in order, as lists of fields."""
    here = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    # text is held at the version of the earlier plans, which AIHC's lock
    # file has for macOS too; Hackage has a newer one.
    constraints = ['text ==2.1.4']
    if not full:
        constraints += ['aihc -hackage', 'aihc -pretty-ui']
    planner = Planner(here + '/vendor/aihc/bin/aihc', hackage, constraints)
    decided, needs_of = planner.plan()
    rows = {}
    for name, candidate in decided.items():
        needs = sorted(needs_of[name])
        archive = cabal = ''
        where = candidate.where
        if candidate.kind == 'hackage':
            archive = planner.hackage.archive_sha256(name, candidate.version)
            cabal = hashlib.sha256(candidate.cabal_bytes).hexdigest()
        elif candidate.kind == 'local':
            where = 'vendor/aihc/' + os.path.relpath(where, planner.aihc)
        rows[name] = [name, show(candidate.version), candidate.kind, where, archive, cabal,
                      ','.join(needs)]
    # AIHC's order: by name, each after the packages it needs.
    remaining = sorted(rows)
    emitted = []
    while remaining:
        ready = [n for n in remaining if all(d in emitted for d in needs_of[n])]
        name = ready[0] if ready else remaining[0]
        remaining.remove(name)
        emitted.append(name)
    return [rows[name] for name in emitted]


def main():
    for row in make_plan('--full' in sys.argv, Hackage()):
        print('\t'.join(row))


if __name__ == '__main__':
    main()
