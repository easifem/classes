!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: PoroMechanicsModelFactory allocates a LinearPoroElasticModel_

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearPoroElasticModel_Class, ONLY: LinearPoroElasticModel_
USE MaterialFactory, ONLY: PoroMechanicsModelFactory
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the name LinearPoroElasticModel gives a LinearPoroElasticModel_
BLOCK
  CLASS(AbstractSolidMechanicsModel_), POINTER :: model
  model => PoroMechanicsModelFactory("LinearPoroElasticModel")
  CALL OK(ASSOCIATED(model), "LinearPoroElasticModel: associated")
  CALL OK(IsLinearPoroElastic(model), &
          "LinearPoroElasticModel: dynamic type")
  DEALLOCATE (model)
END BLOCK

! Test 2: the name is not case-sensitive
BLOCK
  CLASS(AbstractSolidMechanicsModel_), POINTER :: model
  model => PoroMechanicsModelFactory("linearporoelasticmodel")
  CALL OK(IsLinearPoroElastic(model), "lower case name: dynamic type")
  DEALLOCATE (model)
END BLOCK

CONTAINS

! Returns true if the dynamic type is exactly LinearPoroElasticModel_
FUNCTION IsLinearPoroElastic(obj) RESULT(ans)
  CLASS(AbstractSolidMechanicsModel_), INTENT(IN) :: obj
  LOGICAL :: ans
  ans = .FALSE.
  SELECT TYPE (obj)
  TYPE IS (LinearPoroElasticModel_)
    ans = .TRUE.
  END SELECT
END FUNCTION IsLinearPoroElastic

END PROGRAM main
