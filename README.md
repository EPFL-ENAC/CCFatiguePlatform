# CCFatigue Platform

CCFatiguePlatform is an initiative from CCLab that aims to develop a web application to faciltate manipulation and harmonized storage of composite materials testing datasets.

[Demo](https://ccfatigue-test.epfl.ch/)

## Upload a dataset

Use the page "Material database > Data upload" of the website. It shows the fields to fill
in, and checks the answers and the files.

Each specimen has one data file, `.csv` or `.xlsx`. The first row contains the name and the
unit of each column, for example `Load [kN]`.

# How to use on your desktop

## Secrets

```bash
mkdir -p secrets && cat <<EOF > secrets/.env
POSTGRES_USER=ccfatigue
POSTGRES_PASSWORD=change-it!
mail_from=sender@email.com
mail_username=your_username
mail_password=your_password
mail_server=your_server
mail_port=your_mailport
mail_tls=True/False
mail_ssl=True/False
website_url=https://address.of.the.website
first_admin_email=first.admin@email.com
EOF
```

The website sends its emails with the `mail_` settings: to the admins when a dataset is
submitted, and to the uploader when it is rejected. `website_url` is used for the links.

`first_admin_email` is the first person who can log in on the page `/admin`. It is only used
when the list of admins is empty.

The EPFL login is not connected yet, so nobody can log in. On your computer only, add
`dev_login_email` with the email of an admin: the button then logs in without any password.

## First time setup

```bash
make install
```

## Run Backend

```bash
make dev-database
make dev-backend
```

## Import the datasets of the `Data` folder

Only once for each database. The backend keeps its data when it restarts.

On your computer, from the root folder of the project:

```bash
make import-datasets
```

On a server with Docker, from the folder that contains `docker-compose.yml`:

```bash
docker compose exec backend python -m ccfatigue.import_datasets
```

## Run Frontend

```bash
make dev-frontend
```

# Dev tools

## Re-generate API bindings btw backend and frontend

```bash
make api
```

# Server provisioning

```bash
make run
```

# App architecture

![flowchart_CCFATIGUE.png](flowchart_CCFATIGUE.png)

# Original analysis fortran modules

The modules have been removed from the project but can be viewed [here](https://github.com/EPFL-ENAC/CCFatiguePlatform/tree/cde13599121bceb95d579adfe3e56056ba622d60/CCFatigue_modules).

# License

MIT

# Contributors

Charlotte Weil, Samuel Bancal, David Tang, Nicolas Dubois, Pierre Guilbert, Yannick Marcon Scott M. Salmon, Anastasios Vassilopoulos, Shayan Khalooei
