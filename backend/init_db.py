from pathlib import Path

from alembic.command import upgrade
from alembic.config import Config

BACKEND = Path(__file__).resolve().parent


def upgrade_database():
    """Create or update the tables. The data inside them is kept."""
    config = Config(str(BACKEND / "alembic.ini"))
    config.set_main_option("script_location", str(BACKEND / "alembic"))
    upgrade(config, "head")
