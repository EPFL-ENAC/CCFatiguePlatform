from sqlalchemy import (
    JSON,
    Boolean,
    Column,
    Date,
    DateTime,
    Enum,
    Float,
    ForeignKey,
    Integer,
    String,
    func,
)
from sqlalchemy.orm import relationship
from ccfatigue.services.database import Base


class Experiment(Base):
    __tablename__ = "experiment"
    __table_args__ = {'extend_existing': True}
    id = Column(Integer, primary_key=True)
    ...
    # General
    laboratory = Column(String)
    researcher = Column(String)
    date = Column(String)
    experiment_type = Column(Enum("FA", "QS", "OT", name="experiment_type"))
    # "aggregated": only the final values of each specimen, without its measurements
    data_level = Column(
        Enum("measurements", "aggregated", name="data_level"),
        server_default="measurements",
        nullable=False,
    )
    fa_experiment_type = Column(String)
    qs_experiment_type = Column(String)
    ot_experiment_type = Column(String)
    ot_add_info = Column(String)
    fracture_mode_fm = Column(Enum("Mode I", "Mode II", "Mode III", "Mixed-Mode", name="fracture_mode_fm"))
    fm_add_info = Column(String)
    control_mode = Column(Enum("Load Controlled", "Displacement Controlled", "Strain controlled", name="control_mode"))
    fatigue_loading_type_flt = Column(Enum("CA", "VA", "BL", "Other", name="fatigue_loading_type_flt"))
    flt_add_info = Column(String)
    measuring_equipment = Column(String)
    loading_rate = Column(Float)

    # Publication
    publication_doi = Column(String)

    # Material Info
    material_tested = Column(String)
    material_type_sample_type = Column(String)
    sample_type_add_info = Column(String)
    material_type_fiber_material = Column(String)
    material_type_fiber_form = Column(String)
    material_type_area_density = Column(String)
    material_type_resin = Column(String)
    material_type_hardener = Column(String)
    material_type_mixing_ratio = Column(String)
    other_polymers_add_info = Column(String)

    curing_time = Column(Float)
    curing_temperature = Column(Float)
    curing_pressure = Column(Float)
    postcuring_time = Column(Float)
    postcuring_temperature = Column(Float)
    postcuring_pressure = Column(Float)
    glue = Column(String)
    glue_curing_time = Column(Float)
    glue_curing_temperature = Column(Float)
    glue_curing_pressure = Column(Float)

    # Laminates
    laminates_and_assemblies_stacking_sequence = Column(String)
    laminates_and_assemblies_fiber_volume_ratio = Column(Float)

    # Fatigue
    fatigue_r_ratio = Column(Float)
    fatigue_frequency = Column(Float)

    tests = relationship("Test", cascade="all, delete", back_populates="experiment")


class Test(Base):
    __tablename__ = "test"
    __table_args__ = {'extend_existing': True}
    id = Column(Integer, primary_key=True)

    experiment_id = Column(Integer, ForeignKey("experiment.id"))
    experiment = relationship("Experiment", back_populates="tests")

    sequential_number = Column(Integer)
    specimen_name = Column(String)
    test_date = Column(Date)
    number_of_cycles = Column(Integer)
    maximum_load = Column(Float)
    run_out = Column(Boolean)

    # Only for aggregated fatigue data. The stress is in MPa.
    stress_ratio = Column(Float)
    maximum_stress = Column(Float)

    # Only for aggregated quasi-static data: given by the uploader, not calculated.
    strength = Column(Float)  # MPa
    failure_strain = Column(Float)  # ratio: 0.01 is 1 %
    young_modulus = Column(Float)  # GPa
    poisson_ratio = Column(Float)
    toughness = Column(Float)  # MPa, area under the stress-strain curve

    length = Column(Float)
    width = Column(Float)
    thickness = Column(Float)
    initial_crack_length = Column(Float)
    t = Column(Float)  
    l_prime = Column(Float)  

    temperature = Column(Float)
    humidity = Column(Float)

    subset_size = Column(Float)
    step_size = Column(Float)

    measuring_points = relationship("MeasuringPoint", cascade="all, delete", back_populates="test")


class MeasuringPoint(Base):
    __tablename__ = "measuring_point"
    __table_args__ = {'extend_existing': True}
    id = Column(Integer, primary_key=True)

    test_id = Column(Integer, ForeignKey("test.id"))
    test = relationship("Test", back_populates="measuring_points")

    measuring_point_id = Column(Integer)
    x_coordinate = Column(Float)
    y_coordinate = Column(Float)


class Submission(Base):
    """One upload, from the moment it is sent to the decision of the admin."""

    __tablename__ = "submission"
    id = Column(Integer, primary_key=True)

    status = Column(
        Enum(
            "checking",
            "failed",
            "waiting for approval",
            "approved",
            "rejected",
            "hidden",
            name="submission_status",
        ),
        nullable=False,
    )
    # Empty for the datasets that were not uploaded on the website
    uploader_email = Column(String)
    check_report = Column(JSON)
    corrections = Column(JSON)
    created_at = Column(
        DateTime(timezone=True), server_default=func.now(), nullable=False
    )

    # Decision of the admin
    reviewed_at = Column(DateTime(timezone=True))
    reviewed_by = Column(Integer, ForeignKey("user_account.id"))
    rejection_reason = Column(String)

    # Unique: an experiment comes from one submission only
    experiment_id = Column(Integer, ForeignKey("experiment.id"), unique=True)


class TestResult(Base):
    """Key results of one specimen, calculated once and then only read."""

    __tablename__ = "test_result"
    id = Column(Integer, primary_key=True)

    # Unique: new results replace the old ones
    test_id = Column(Integer, ForeignKey("test.id"), unique=True, nullable=False)
    code_version = Column(String, nullable=False)
    calculated_at = Column(DateTime(timezone=True), nullable=False)

    # Only the results that apply to the type of test are filled in.
    # Fatigue
    n_fail = Column(Integer)
    stress_at_failure = Column(Float)
    strain_at_failure = Column(Float)
    total_dissipated_energy = Column(Float)
    warning_messages = Column(Boolean)

    # Fatigue with fracture, once for each method (MBT, MCC, ECM)
    c_paris_mbt = Column(Float)
    c_paris_mcc = Column(Float)
    c_paris_ecm = Column(Float)
    m_paris_mbt = Column(Float)
    m_paris_mcc = Column(Float)
    m_paris_ecm = Column(Float)
    g_th_mbt = Column(Float)
    g_th_mcc = Column(Float)
    g_th_ecm = Column(Float)

    # Quasi-static
    toughness = Column(Float)
    young_modulus = Column(Float)
    poisson_ratio = Column(Float)

    # Quasi-static with fracture, once for each method
    g_init_mbt = Column(Float)
    g_init_mcc = Column(Float)
    g_init_ecm = Column(Float)
    bridging_length_mbt = Column(Float)
    bridging_length_mcc = Column(Float)
    bridging_length_ecm = Column(Float)
    g_plateau_mbt = Column(Float)
    g_plateau_mcc = Column(Float)
    g_plateau_ecm = Column(Float)


class DataFile(Base):
    """Path and kind of one file of the file storage."""

    __tablename__ = "data_file"
    id = Column(Integer, primary_key=True)

    submission_id = Column(Integer, ForeignKey("submission.id"), nullable=False)
    # Empty for an original file that concerns the whole experiment
    test_id = Column(Integer, ForeignKey("test.id"))

    kind = Column(
        Enum("original upload", "measurements", "curves", name="data_file_kind"),
        nullable=False,
    )
    path = Column(String, unique=True, nullable=False)
    original_name = Column(String)
    created_at = Column(
        DateTime(timezone=True), server_default=func.now(), nullable=False
    )


class UserAccount(Base):
    """One admin. The login is done by EPFL, so no password is stored."""

    __tablename__ = "user_account"
    id = Column(Integer, primary_key=True)

    email = Column(String, unique=True, nullable=False)
    name = Column(String)
    role = Column(Enum("admin", name="user_role"), nullable=False)
    created_at = Column(
        DateTime(timezone=True), server_default=func.now(), nullable=False
    )


class AdminSession(Base):
    """An admin who is logged in. It is deleted at the logout."""

    __tablename__ = "admin_session"
    token_hash = Column(String, primary_key=True)

    # Without the admin, there is no session any more.
    user_id = Column(ForeignKey("user_account.id", ondelete="CASCADE"), nullable=False)
    expires_at = Column(DateTime(timezone=True), nullable=False)
