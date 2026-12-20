#!/usr/bin/env python3
"""Regressions for scripts/porting-regressions and the accepted losses scripts/repin-upstream writes."""
import importlib.machinery
import importlib.util
from pathlib import Path
import unittest


def load(name):
    loader = importlib.machinery.SourceFileLoader(name.replace('-', '_'), str(Path(__file__).with_name(name)))
    module = importlib.util.module_from_spec(importlib.util.spec_from_loader(loader.name, loader))
    loader.exec_module(module)
    return module


gate = load('porting-regressions')
repin = load('repin-upstream')
A, B = ('a.dark', 'M.a'), ('b.dark', 'M.b')


class Gate(unittest.TestCase):
    def test_a_loss_fails_unless_accepted(self):
        now, main = {A: ('upstream-dependency', '')}, {A: ('compiles', '')}
        self.assertEqual(gate.compare(now, main, {}), ([A], []))
        self.assertEqual(gate.compare(now, main, {A: 'needs Builtin.x'}), ([], []))

    def test_an_accepted_entry_that_compiles_again_or_is_gone_is_stale(self):
        main = {A: ('compiles', ''), B: ('compiles', '')}
        accepted = {A: 'needs Builtin.x', B: 'needs Builtin.y'}
        self.assertEqual(gate.compare({A: ('replaced', '')}, main, accepted), ([], [A, B]))


class Reason(unittest.TestCase):
    def test_the_reason_is_the_missing_name_at_the_end_of_the_chain(self):
        diagnostics = {
            'M.Tests.helper': ('upstream-dependency', "M.Tests.helper: Unknown function or value 'run'"),
            'M.Tests.run': ('upstream-dependency', "M.Tests.run: Unknown function or value 'Builtin.x'"),
        }
        self.assertEqual(repin.root_reason(diagnostics, 'M.Tests.helper'),
                         "M.Tests.run: Unknown function or value 'Builtin.x'")


if __name__ == '__main__':
    unittest.main()
