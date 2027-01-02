#!/usr/bin/env python3
"""Checks of the check run on a built libaccesskit.so (scripts/accesskit_library.py):

    python3 -m unittest scripts.test_accesskit_library -v
"""

import unittest

from scripts.accesskit_library import declared_functions, exported_functions, needed_libraries, newest_glibc, problems

_HEADER = """
typedef void (*accesskit_action_handler_callback)(
    struct accesskit_action_request *request, void *userdata);
typedef struct accesskit_node accesskit_node;
struct accesskit_node *accesskit_node_new(accesskit_role role);
void accesskit_unix_adapter_update_if_active(
    struct accesskit_unix_adapter *adapter,
    accesskit_tree_update_factory update_factory,
    void *update_factory_userdata);
"""

_NM = """
0000000000012340 T accesskit_node_new
0000000000012350 T accesskit_unix_adapter_update_if_active
0000000000099990 D accesskit_table
"""

_OBJDUMP = """
Dynamic Section:
  NEEDED               libgcc_s.so.1
  NEEDED               libc.so.6

Version References:
  required from libc.so.6:
    0x06969194 0x00 05 GLIBC_2.9
    0x069691b4 0x00 04 GLIBC_2.34
  required from libgcc_s.so.1:
    0x0b792650 0x00 03 GCC_3.0
"""

_BOTH = {"accesskit_node_new", "accesskit_unix_adapter_update_if_active"}


class ReadingTests(unittest.TestCase):
    def test_the_header_declares_functions_not_callback_types(self) -> None:
        self.assertEqual(_BOTH, declared_functions(_HEADER))

    def test_only_functions_count_as_exported(self) -> None:
        self.assertEqual(_BOTH, exported_functions(_NM))

    def test_glibc_versions_are_compared_as_numbers(self) -> None:
        self.assertEqual((2, 34), newest_glibc(_OBJDUMP))

    def test_the_libraries_it_loads_are_read(self) -> None:
        self.assertEqual({"libgcc_s.so.1", "libc.so.6"}, needed_libraries(_OBJDUMP))


class ProblemTests(unittest.TestCase):
    def test_a_library_that_matches_its_header_has_none(self) -> None:
        self.assertEqual([], problems(_HEADER, _NM, _OBJDUMP, (2, 35)))

    def test_a_declared_function_the_library_lacks_is_named(self) -> None:
        nm = "0000000000012340 T accesskit_node_new\n"
        self.assertEqual(
            ["not exported: accesskit_unix_adapter_update_if_active"], problems(_HEADER, nm, _OBJDUMP, (2, 35))
        )

    def test_a_header_with_no_functions_is_a_fault_in_the_check(self) -> None:
        self.assertEqual(["the header declares no functions"], problems("", _NM, _OBJDUMP, (2, 35)))

    def test_a_newer_glibc_than_allowed_is_named(self) -> None:
        self.assertEqual(["needs glibc 2.34, newer than 2.31"], problems(_HEADER, _NM, _OBJDUMP, (2, 31)))

    def test_a_library_a_bare_system_may_lack_is_named(self) -> None:
        objdump = _OBJDUMP.replace("libgcc_s.so.1\n  NEEDED", "libdbus-1.so.3\n  NEEDED", 1)
        self.assertEqual(["loads libdbus-1.so.3"], problems(_HEADER, _NM, objdump, (2, 35)))


if __name__ == "__main__":
    unittest.main()
