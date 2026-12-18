#!/usr/bin/env python3
"""Count compiler dispositions of the imported Dark sources from porting/upstream-annotations.tsv."""
from __future__ import annotations
import argparse
import hashlib
from collections import Counter, defaultdict
import json
import re
from pathlib import Path
import subprocess
import tempfile
import ledger_sources as sources

ROOT = sources.ROOT
ANNOTATIONS = 'porting/upstream-annotations.tsv'
REPORT = 'TestResults/porting/ledger.md'
TEST_KINDS = {'named-test', 'assertion'}


def imported_paths(root):
    paths = [line.strip() for line in (root / 'porting/upstream-sources.list').read_text().splitlines()
             if line.strip() and not line.startswith('#')]
    if paths != sorted(set(paths)):
        raise ValueError('Imported paths must be unique and sorted')
    for path in paths:
        p = Path(path)
        if p.is_absolute() or '..' in p.parts or p.suffix != '.dark' or not path.startswith(
                ('packages/', 'backend/testfiles/execution/')):
            raise ValueError('Invalid imported path: ' + path)
    actual = {str(p.relative_to(root / 'upstream')) for directory in ('packages', 'backend/testfiles/execution')
              for p in (root / 'upstream' / directory).rglob('*.dark')}
    if set(paths) != actual:
        raise ValueError('Imported manifest differs from the complete source tree')
    return paths


def inventory(root, build_dir):
    paths = imported_paths(root)
    adapter = root / build_dir / 'default/tools/ledger/parse_sources.exe'
    with tempfile.TemporaryDirectory(prefix='source-ledger-') as temporary:
        manifest, report = (Path(temporary) / name for name in ('manifest.json', 'inventory.json'))
        manifest.write_text(json.dumps(['upstream/' + p for p in paths]))
        subprocess.run([str(adapter), str(root), str(manifest),
                        str(root / 'porting/compiler-reasons.json'),
                        str(root / 'porting/upstream-annotations.tsv'), str(report)], check=True, cwd=root)
        rows = json.loads(report.read_text())['sources']
    if [r['source'] for r in rows] != ['upstream/' + p for p in paths]:
        raise ValueError('Native inventory did not account for every imported source')
    failures = [r for r in rows if not r['parsed']]
    if failures:
        raise ValueError('\n'.join(r['source'] + ': ' + '; '.join(r['diagnostics']) for r in failures))
    return rows


def stale_blocks(rows):
    """Items blocked for a dependency darkc could not check that it compiles now: each names the
    dependency, as "Unknown function or value 'X'", resolved from the item's module outward.
    Unblocking the dependency does not recheck what names it, so these are found here. A name
    darkc cannot see although it compiles is a compiler gap, not an upstream dependency."""
    status = {item['name']: item['compiler'].get('status') for row in rows for item in row['items']}
    stale = []
    for row in rows:
        for item in row['items']:
            compiler = item['compiler']
            if compiler.get('status') != 'blocked' or compiler.get('reason') != 'upstream-dependency':
                continue
            match = re.search(r"Unknown function or value '([^']+)'", compiler.get('diagnostic', ''))
            if not match:
                continue
            module = item['name'].split('.')[:-1]
            for depth in range(len(module), 0, -1):
                dependency = '.'.join(module[:depth] + [match[1]])
                if dependency in status:
                    if status[dependency] in ('run', 'replace'):
                        stale.append(item['name'] + ': ' + dependency + ' compiles now')
                    break
    return stale


def verify_pin(root, upstream, rows):
    pin = sources.read_yaml(root / 'porting/sources.yaml')['upstream_revision']
    blobs = sources.checked_files(upstream, pin)
    expected = {p for p in blobs if p.endswith('.dark') and p.startswith(
        ('packages/', 'backend/testfiles/execution/'))}
    if expected != {r['source'].removeprefix('upstream/') for r in rows}:
        raise ValueError('Imported inventory does not contain the complete pinned corpus')
    for row in rows:
        path = row['source']
        if (root / path).read_bytes() != blobs[path.removeprefix('upstream/')]:
            raise ValueError('Imported source differs from the pin: ' + path)


def git_tree(directory):
    """The Git tree id of a directory of regular files, as `git rev-parse REV:packages` prints it."""
    entries = []
    for child in directory.iterdir():
        if child.is_dir():
            mode, digest = b'40000', git_tree(child)
        else:
            body = child.read_bytes()
            mode, digest = b'100644', hashlib.sha1(b'blob %d\0' % len(body) + body).digest()
        entries.append((child.name.encode() + (b'/' if child.is_dir() else b''), mode, child.name.encode(), digest))
    body = b''.join(mode + b' ' + name + b'\0' + digest for _, mode, name, digest in sorted(entries))
    return hashlib.sha1(b'tree %d\0' % len(body) + body).digest()


def verify_tree(root):
    expected = sources.read_yaml(root / 'porting/sources.yaml')['upstream_packages_tree']
    if git_tree(root / 'upstream/packages').hex() != expected:
        raise ValueError('upstream/packages differs from the pinned packages tree; '
                         'compiler decisions belong in porting/upstream-annotations.tsv')


def capabilities(root, filename):
    value = sources.read_yaml(root / filename)
    if set(value) != {'schema', 'groups'} or value['schema'] != 2:
        raise ValueError('Invalid capability ledger: ' + filename)
    counts = Counter()
    for rows in value['groups'].values():
        for name, row in rows.items():
            status = row if isinstance(row, str) else row.get('status')
            if status not in {'supported', 'partial', 'missing', 'unassessed', 'excluded'}:
                raise ValueError('Invalid capability status: ' + name)
            if status in {'partial', 'missing', 'excluded'} and (not isinstance(row, dict) or not row.get('notes')):
                raise ValueError('Explain capability gap: ' + name)
            counts[status] += 1
    return dict(sorted(counts.items()))


def summarize(root, rows):
    counts, reasons, kinds, identities = defaultdict(Counter), defaultdict(Counter), Counter(), set()
    failures, failure_reasons, failure_sources = defaultdict(Counter), defaultdict(Counter), defaultdict(Counter)
    for row in rows:
        for item in row['items']:
            identity = (row['source'], item['kind'], item['name'], item['line'], item['column'])
            if identity in identities:
                raise ValueError('Duplicate native inventory entry: ' + repr(identity))
            identities.add(identity)
            area = 'tests' if item['kind'] in TEST_KINDS else 'stdlib' if row['source'].startswith(
                'upstream/packages/darklang/stdlib/') else 'packages'
            disposition = item['compiler']
            if disposition.get('reason') == 'pending-validation':
                raise ValueError('Unclassified imported test: ' + row['source'] + '#' + item['name'])
            if disposition['status'] == 'xfail':
                classification = disposition.get('classification')
                phase = disposition.get('phase')
                if classification not in {'aot-rejection', 'missing-support', 'upstream-bug'}:
                    raise ValueError('Expected failure requires a classification: ' + row['source'] + '#' + item['name'])
                if phase not in {'compile', 'runtime'} or (classification == 'aot-rejection' and phase != 'compile'):
                    raise ValueError('Invalid expected failure phase: ' + row['source'] + '#' + item['name'])
                failures[classification][phase] += 1
                failure_reasons[classification][disposition['reason']] += 1
                failure_sources[classification][row['source']] += 1
            counts[area][disposition['status']] += 1
            if 'reason' in disposition:
                reasons[area][disposition['reason']] += 1
            kinds[item['kind']] += 1
    builtin = sources.read_yaml(root / 'porting/builtins.yaml')
    builtin_counts = Counter(status if isinstance(status, str) else status['status']
                             for items in builtin['files'].values() for status in items.values())
    return dict(upstream=sources.read_yaml(root / 'porting/sources.yaml'), source_files=len(rows),
                kinds=dict(sorted(kinds.items())), features=capabilities(root, 'porting/language-features.yaml'),
                parser=capabilities(root, 'porting/parser.yaml'), builtins=dict(sorted(builtin_counts.items())),
                dispositions={area: dict(sorted(values.items())) for area, values in sorted(counts.items())},
                reasons={area: dict(sorted(values.items())) for area, values in sorted(reasons.items())},
                expected_failures={
                    classification: dict(phases=dict(sorted(failures[classification].items())),
                                         reasons=dict(sorted(failure_reasons[classification].items())),
                                         sources=dict(sorted(failure_sources[classification].items())))
                    for classification in sorted(failures)})


def in_item_order(text, rows):
    """The annotations with rows ordered by path, then the item's line, as scripts/repin-upstream writes them,
    so independent changes land on different lines."""
    lines = {}
    for row in rows:
        for item in row['items']:
            key = (row['source'].removeprefix('upstream/'), item['name'])
            lines[key] = min(lines.get(key, item['line']), item['line'])
    text = text.splitlines(True)
    start = next((i for i, line in enumerate(text) if line.strip() and not line.startswith('#')), len(text))
    header, body = text[:start], [line.rstrip('\n') + '\n' for line in text[start:] if line.strip()]
    return ''.join(header + sorted(body, key=lambda line: (
        line.split('\t')[0].encode(), lines.get(tuple(line.split('\t')[:2]), 0))))


def markdown(summary):
    lines = ['# Current compiler port status', '', '[How to read and update this ledger](../../docs/porting/README.md).', '',
             'Interpreter revision: `' + summary['upstream']['upstream_revision'] + '`.', '',
             f"The complete corpus contains {summary['source_files']:,} source files. Items are counted from the parsed sources and [their annotations](../../porting/upstream-annotations.tsv).", '',
             'A run disposition means selected, not a passing execution receipt. Replacement contracts are checked independently.', '',
             '| Area | Source dispositions |', '| --- | --- |']
    for area, counts in summary['dispositions'].items():
        lines.append('| ' + area + ' | ' + ', '.join(f'{n:,} {status}' for status, n in counts.items()) + ' |')
    lines += ['', '## Expected test failures', '',
              'Verified AOT rejection contracts cover programs rejected under the compiler’s static rules; they are not unfinished support.',
              'Missing support includes compiler bugs, unavailable dependencies and test-runner gaps. Counts describe source contracts; execution receipts remain separate.', '',
              'Upstream bugs record interpreter behavior or test expectations that the compiler deliberately rejects as incorrect; they are separate from missing support.', '',
              '| Class | Compile | Runtime | Total |', '| --- | ---: | ---: | ---: |']
    for classification, values in summary['expected_failures'].items():
        phases = values['phases']
        lines.append(f"| `{classification}` | {phases.get('compile', 0):,} | {phases.get('runtime', 0):,} | {sum(phases.values()):,} |")
    lines += ['', '| Class | Reason | Tests |', '| --- | --- | ---: |']
    lines += [f'| `{classification}` | `{reason}` | {n:,} |'
              for classification, values in summary['expected_failures'].items()
              for reason, n in values['reasons'].items()]
    lines += ['', '### Remaining support by source', '',
              'A named test remains one case even when it contains several assertions.', '',
              '| Source | Tests |', '| --- | ---: |']
    pin = 'https://github.com/darklang/dark/blob/' + summary['upstream']['upstream_revision'] + '/'
    lines += [f'| [{path.removeprefix("upstream/")}]({pin}{path.removeprefix("upstream/")}) | {n:,} |'
              for path, n in summary['expected_failures'].get('missing-support', {}).get('sources', {}).items()]
    lines += ['', '| Kind | Items |', '| --- | --- |']
    lines += [f'| {kind} | {n:,} |' for kind, n in summary['kinds'].items()]
    lines += ['', '## Reasons', '', 'Tags are defined in [the glossary](../../porting/compiler-reasons.json).', '',
              '| Area | Tag | Items |', '| --- | --- | --- |']
    lines += [f'| {area} | `{reason}` | {n:,} |' for area, reasons in summary['reasons'].items() for reason, n in reasons.items()]
    lines += ['', '## Separate capability assessments', '', '| Area | Assessments |', '| --- | --- |']
    for area in ('features', 'parser', 'builtins'):
        lines.append('| ' + area + ' | ' + ', '.join(f'{n:,} {status}' for status, n in summary[area].items()) + ' |')
    return '\n'.join(lines) + '\n'


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--build-dir', type=Path, default=Path('_build'))
    parser.add_argument('--upstream', type=Path, help='Also verify source bodies against the pinned Git blobs')
    parser.add_argument('--check', action='store_true')
    args = parser.parse_args()
    subprocess.run([str(ROOT / args.build_dir / 'default/tools/ledger/check_sources.exe'), str(ROOT)], check=True, cwd=ROOT)
    verify_tree(ROOT)
    rows = inventory(ROOT, args.build_dir)
    blocks = stale_blocks(rows)
    if blocks:
        raise ValueError('Blocked on a dependency that compiles now; remove these rows and run '
                         'check_sources, or call one a compiler-gap if it still fails:\n' + '\n'.join(blocks))
    if args.upstream:
        verify_pin(ROOT, args.upstream.resolve(), rows)
    summary = summarize(ROOT, rows)
    annotations = ROOT / ANNOTATIONS
    text = annotations.read_text()
    ordered = in_item_order(text, rows)
    if text != ordered:
        if args.check:
            raise ValueError(ANNOTATIONS + ' is out of item order; scripts/update-ledger.py sorts it')
        annotations.write_text(ordered)
    report = ROOT / REPORT
    report.parent.mkdir(parents=True, exist_ok=True)
    report.write_text(markdown(summary))
    print(f"Source ledger: {len(rows)} files, {sum(summary['kinds'].values())} items; report in {REPORT}")


if __name__ == '__main__':
    main()
