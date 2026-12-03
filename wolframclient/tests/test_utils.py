from __future__ import absolute_import, print_function, unicode_literals

import subprocess
import sys

from wolframclient.utils.logger import str_trim
from wolframclient.utils.tests import TestCase as BaseTestCase


class TestCase(BaseTestCase):
    def test_str_trim_no_limit(self):
        self.assertEqual(str_trim("abcde"), "abcde")

    def test_str_trim_above_limit(self):
        self.assertEqual(str_trim("abcde", max_char=3), "abc...(2 more)")

    def test_str_trim_eq_limit(self):
        self.assertEqual(str_trim("abc", max_char=3), "abc")

    def test_serialization_starts_no_process(self):
        # multiprocessing.Lock() starts multiprocessing's resource tracker under the spawn and
        # forkserver start methods. The tracker inherits sys.stderr and outlives the caller.
        code = (
            "import multiprocessing, sys; multiprocessing.set_start_method('spawn'); "
            "from wolframclient.serializers import export; export([1, 2, 3]); "
            "print('multiprocessing.resource_tracker' in sys.modules)"
        )
        output = subprocess.check_output([sys.executable, "-c", code])
        self.assertEqual(output.strip(), b"False")
