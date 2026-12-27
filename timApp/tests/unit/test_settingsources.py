"""Unit tests for keeping track of the blocks that settings come from."""
import unittest

from timApp.document.settingsources import BlockRef, SettingSource, SettingSources
from timApp.document.yamlblock import YamlBlock


def block(md: str, par_id: str) -> YamlBlock:
    """
    Makes settings that come from the given block.

    :param md: The settings as YAML.
    :param par_id: The id of the block.
    :return: The settings with their sources.
    """
    result = YamlBlock.from_markdown(md)
    result.set_source(SettingSource(BlockRef(1, par_id)))
    return result


def merged(*mds: str) -> YamlBlock:
    """
    Merges settings that come from the blocks b0, b1 and so on.

    :param mds: The settings of the blocks as YAML.
    :return: The merged settings with their sources.
    """
    result = YamlBlock()
    for i, md in enumerate(mds):
        result = result.merge_with(block(md, f"b{i}"))
    return result


class SettingSourcesTest(unittest.TestCase):
    """Tests that merging settings merges their sources by the same rules."""

    def check(
        self, settings: YamlBlock, path: list[str], expected: list[tuple[str, bool]]
    ) -> None:
        """
        Checks the definitions of a setting.

        :param settings: The merged settings.
        :param path: The keys that lead to the setting.
        :param expected: The ids of the blocks and whether they are in effect.
        """
        node = settings.sources or SettingSources()
        for key in path:
            node = node.children[key]
        self.assertEqual(
            expected, [(d.source.block.par_id, d.effective) for d in node.definitions]
        )

    def test_not_tracked_by_default(self):
        """Settings have no sources unless they are asked for."""
        a = YamlBlock.from_markdown("a: 1")
        self.assertIsNone(a.merge_with(YamlBlock.from_markdown("a: 2")).sources)

    def test_replace(self):
        """The last block that gives a value is in effect."""
        r = merged("macros:\n  a: 1\n  b: 1", "macros:\n  a: 2", "macros:\n  c: 3")
        self.assertEqual({"macros": {"a": 2, "b": 1, "c": 3}}, r)
        self.check(r, ["macros", "a"], [("b0", False), ("b1", True)])
        self.check(r, ["macros", "b"], [("b0", True)])
        self.check(r, ["macros", "c"], [("b2", True)])

    def test_same_value(self):
        """Of equal values the last one is in effect, as only its change matters."""
        r = merged("macros:\n  a: 1", "macros:\n  a: 1")
        self.check(r, ["macros", "a"], [("b0", False), ("b1", True)])

    def test_append(self):
        """All the blocks of an appended value are in effect."""
        md = "globalmacros:\n  ADDFOREVERY: |!!\n%s\n!!"
        r = merged(md % "x", md % "y")
        self.assertEqual("xy", r["globalmacros"]["ADDFOREVERY"])
        self.check(r, ["globalmacros", "ADDFOREVERY"], [("b0", True), ("b1", True)])

    def test_hints(self):
        """The merge hints of the settings decide what is in effect."""
        r = merged("a: x", "a: |!! r?\ny\n!!")
        self.assertEqual({"a": "x"}, r)
        self.check(r, ["a"], [("b0", True), ("b1", False)])
        r = merged("a: x", "a: |!! a\ny\n!!")
        self.assertEqual({"a": "xy"}, r)
        self.check(r, ["a"], [("b0", True), ("b1", True)])

    def test_only_existing(self):
        """The hint r! has an effect only if there is something to replace."""
        r = merged("a: 1", "a: 2 #r!\nm:\n  b: 2 #r!\n  c: 3")
        self.assertEqual({"a": 2, "m": {"c": 3}}, r)
        self.check(r, ["a"], [("b0", False), ("b1", True)])
        self.check(r, ["m", "b"], [("b1", False)])
        self.check(r, ["m", "c"], [("b1", True)])

    def test_type_changes(self):
        """A value that replaces a dictionary overrides also the values inside it."""
        r = merged("a:\n  b: 1", "a: 2")
        self.assertEqual({"a": 2}, r)
        self.check(r, ["a", "b"], [("b0", False)])
        self.check(r, ["a"], [("b0", False), ("b1", True)])

    def test_merging_keeps_originals(self):
        """Merging does not change the sources of the merged settings."""
        a, b = block("a:\n  b: 1", "b0"), block("a:\n  b: 2", "b1")
        a.merge_with(b).merge_with(a)
        self.check(a, ["a", "b"], [("b0", True)])
        self.check(b, ["a", "b"], [("b1", True)])
