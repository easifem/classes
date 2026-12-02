!> author: Shion Shimizu
! date: 2026-12-02
! summary: Create a fluid mechanics model from its name
!
! `newtonianFluid` gives a model; an unknown name raises one error and
! gives a null pointer.

PROGRAM main
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE MaterialFactory, ONLY: FluidMechanicsModelFactory
USE Test_Method, ONLY: OK

IMPLICIT NONE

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
        e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "FluidMechanicsModelFactory: unknown name")
CALL e%SetStopOnError(math%yes)
END PROGRAM main
