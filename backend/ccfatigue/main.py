from fastapi import FastAPI, Request
from fastapi.middleware.cors import CORSMiddleware
from fastapi.responses import JSONResponse
from fastapi_pagination import add_pagination

from ccfatigue import __name__, __version__
from ccfatigue.config import settings
from ccfatigue.intake.drafts.draft_service import DraftError
from ccfatigue.routers import analysis, experiments, intake, root, tests
from ccfatigue.utils.fastapi import use_route_names_as_operation_ids
from init_db import upgrade_database
from ccfatigue.routes import dataset_integration


upgrade_database()

app = FastAPI(
    title=__name__,
    version=__version__,
    root_path=settings.root_path,
)




### NEW MIDDLEWARE START
import traceback

@app.middleware("http")
async def catch_exceptions_middleware(request: Request, call_next):
    try:
        return await call_next(request)
    except Exception as e:
        traceback.print_exc()  # Print error in the terminal
        return JSONResponse(
            status_code=500,
            content={"detail": str(e)},
        )
### NEW MIDDLEWARE END

if settings.cors_enabled:
    print("cors enabled")
else:
    print("cors disabled")
    app.add_middleware(
        CORSMiddleware,
        allow_origins=["*"],
        allow_credentials=True,
        allow_methods=["*"],
        allow_headers=["*"],
    )

app.include_router(root.router)
app.include_router(experiments.router)
app.include_router(tests.router)
app.include_router(analysis.router)
app.include_router(intake.router)
app.add_exception_handler(DraftError, intake.answer_draft_error)
add_pagination(app)
use_route_names_as_operation_ids(app)

app.include_router(dataset_integration.router)