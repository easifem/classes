!> author: Shion Shimizu
! date: 2026-12-02
! summary: Create a fluid mechanics model from its name
!
! `newtonianFluid` gives a model; an unknown name gives a null pointer
! and, in debug builds, raises one error.

PROGRAM main
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE MaterialFactory, ONLY: FluidMechanicsModelFactory
USE Test_Method, ONLY: OK

IMPLICIT NONE

! an unknown name is an error in debug builds only
#ifdef DEBUG_VER
INTEGER, PARAMETER :: one = 1
#else
INTEGER, PARAMETER :: one = 0
#endif

CLASS(AbstractFluidMechanicsModel_), POINTER :: model
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)

model => FluidMechanicsModelFactory("newtonianFluid")
CALL OK(ASSOCIATED(model), "FluidMechanicsModelFactory: newtonianFluid")
IF (ASSOCIATED(model)) DEALLOCATE (model)

CALL e%SetStopOnError(math%no)
nerr = e%GetCounter(EXCEPTION_ERROR)
model => FluidMechanicsModelFactory("unknownModel")
CALL OK(.NOT. ASSOCIATED(model) .AND. &
        e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + one, &
        "FluidMechanicsModelFactory: unknown name")
CALL e%SetStopOnError(math%yes)
END PROGRAM main
