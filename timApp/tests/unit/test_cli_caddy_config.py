import tempfile
import unittest
from pathlib import Path
from unittest.mock import patch

import yaml

from cli.config.config_file import TIMConfig
from cli.config.default_config import CURRENT_REVISION, DEFAULT_CONFIG

# noinspection protected-member
from cli.config.loader import _default_config
from cli.config.migrations import apply_migrations
from cli.util.template import PyTemplate


class CaddyConfigTest(unittest.TestCase):
    # noinspection method-may-be-static
    def render_compose(self, enabled="yes", network="", profile="prod"):
        """Render the Compose template without modifying the local configuration."""
        root = Path(__file__).resolve().parents[3]
        with patch.object(Path, "cwd", return_value=root):
            config = _default_config()
            config.set("caddy", "is_enabled", enabled)
            config.set("caddy", "proxy_network", network)
            config.set("compose", "project_name", "tim01")
            return yaml.safe_load(
                PyTemplate("docker/docker-compose.tmpl.yml").render(
                    config.var_ctx(profile)
                )
            )

    def test_default_caddy(self):
        compose = self.render_compose()
        caddy = compose["services"]["caddy"]
        self.assertEqual(caddy["profiles"], ["prod", "dev", "test"])
        self.assertEqual(caddy["networks"], {"default": {}})
        self.assertNotIn("tim_proxy", compose["networks"])

    def test_external_network(self):
        compose = self.render_compose(network="tim_default")
        self.assertEqual(
            compose["services"]["caddy"]["networks"],
            {"default": {}, "tim_proxy": {"aliases": ["tim01-caddy"]}},
        )
        self.assertEqual(
            compose["networks"]["tim_proxy"],
            {"external": True, "name": "tim_default"},
        )

    def test_disabled_caddy_is_not_test_dependency(self):
        compose = self.render_compose(enabled="no", profile="test")
        self.assertEqual(compose["services"]["caddy"]["profiles"], ["caddy-disabled"])
        self.assertNotIn("caddy", compose["services"]["tests"]["depends_on"])

    def test_migration_preserves_existing_caddy_options(self):
        with tempfile.TemporaryDirectory() as directory:
            path = Path(directory) / "tim.conf"
            config = TIMConfig(str(path))
            config.load_ext_dict(DEFAULT_CONFIG)
            config.set("__meta__", "revision", "2")
            config.set("caddy", "proxy_network", "tim_default")
            config.set("caddy", "is_enabled", "no")
            apply_migrations(config, 2)
            saved = TIMConfig(str(path))
            saved.read(path)
            self.assertEqual(saved.getint("__meta__", "revision"), CURRENT_REVISION)
            self.assertEqual(saved.get("caddy", "proxy_network"), "tim_default")
            self.assertFalse(saved.getboolean("caddy", "is_enabled"))
