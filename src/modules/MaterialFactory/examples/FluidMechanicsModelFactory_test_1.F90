!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: FluidMechanicsModelFactory allocates a NewtonianFluidModel_

PROGRAM main
USE AbstractFluidMechanicsModel_Class, ONLY: AbstractFluidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MaterialFactory, ONLY: FluidMechanicsModelFactory
USE NewtonianFluidModel_Class, ONLY: NewtonianFluidModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the name NewtonianFluidModel gives a NewtonianFluidModel_
BLOCK
  CLASS(AbstractFluidMechanicsModel_), POINTER :: model
  model => FluidMechanicsModelFactory("NewtonianFluidModel")
  CALL OK(ASSOCIATED(model), "NewtonianFluidModel: associated")
  CALL OK(IsNewtonian(model), "NewtonianFluidModel: dynamic type")
  DEALLOCATE (model)
END BLOCK

! Test 2: the short name NewtonianFluid gives the same type
BLOCK
  CLASS(AbstractFluidMechanicsModel_), POINTER :: model
  model => FluidMechanicsModelFactory("NewtonianFluid")
  CALL OK(IsNewtonian(model), "NewtonianFluid: dynamic type")
  DEALLOCATE (model)
END BLOCK

! Test 3: the name is not case-sensitive
BLOCK
  CLASS(AbstractFluidMechanicsModel_), POINTER :: model
  model => FluidMechanicsModelFactory("NEWTONIANFLUIDMODEL")
  CALL OK(IsNewtonian(model), "upper case name: dynamic type")
  DEALLOCATE (model)
END BLOCK

CONTAINS

! Returns true if the dynamic type is NewtonianFluidModel_
FUNCTION IsNewtonian(obj) RESULT(ans)
  CLASS(AbstractFluidMechanicsModel_), INTENT(IN) :: obj
  LOGICAL :: ans
  ans = .FALSE.
  SELECT TYPE (obj)
  TYPE IS (NewtonianFluidModel_)
    ans = .TRUE.
  END SELECT
END FUNCTION IsNewtonian

END PROGRAM main
