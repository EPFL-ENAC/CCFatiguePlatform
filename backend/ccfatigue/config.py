"""
Dynaconf Settings
"""
from dynaconf import Dynaconf, Validator

settings = Dynaconf(
    envvar_prefix=False,
    load_dotenv=True,
    settings_files=[],
    validators=[
        Validator("root_path", default=""),
        Validator("postgres_host", default="localhost"),
        Validator("postgres_port", default=5432),
        Validator("postgres_user", default="ccfatigue"),
        Validator("postgres_password", must_exist=True),
        Validator("postgres_db", default="ccfatigue"),
        Validator("data_path", default="../Data"),
        # Folder of the uploaded files and of the stored curves
        Validator("storage_path", default="../storage"),

        # Limits of the upload for one address. The admins have no limit.
        Validator("max_drafts_per_hour", default=20),
        Validator("max_submissions_per_hour", default=5),

        # Admins. The first one is added at the start, if there is no admin yet.
        Validator("first_admin_email", default=""),
        # Only on your computer: log in with this email, without any password.
        Validator("dev_login_email", default=""),

        # Email settings (new)
        Validator("mail_from", must_exist=True),
        Validator("mail_password", must_exist=True),
        Validator("mail_server", default="smtp.gmail.com"),
        Validator("mail_port", default=587),
        Validator("mail_username", must_exist=True),
        Validator("mail_tls", default=True),
        Validator("mail_ssl", default=False),
        # Address of the website, for the links in the emails
        Validator("website_url", default="http://localhost:8080"),
    ],
)

# `envvar_prefix` = export envvars with `export DYNACONF_FOO=bar`.
# `settings_files` = Load these files in the order.
