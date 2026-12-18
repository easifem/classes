!> author: Shion Shimizu
! date: 2026-12-02
! summary: Create a poromechanics model from its name
!
! `linearPoroElasticModel` gives a model; an unknown name gives a null
! pointer and, in debug builds, raises one error.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE MaterialFactory, ONLY: PoroMechanicsModelFactory
USE Test_Method, ONLY: OK

IMPLICIT NONE

! an unknown name is an error in debug builds only
#ifdef DEBUG_VER
INTEGER, PARAMETER :: one = 1
#else
INTEGER, PARAMETER :: one = 0
#endif

CLASS(AbstractSolidMechanicsModel_), POINTER :: model
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)

model => PoroMechanicsModelFactory("linearPoroElasticModel")
CALL OK(ASSOCIATED(model), "PoroMechanicsModelFactory: linearPoroElastic")
IF (ASSOCIATED(model)) DEALLOCATE (model)

CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
model => PoroMechanicsModelFactory("unknownModel")
CALL OK(.NOT. ASSOCIATED(model) .AND. &
        e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + one, &
        "PoroMechanicsModelFactory: unknown name")
CALL e%SetStopOnError(math%yes)
END PROGRAM main
