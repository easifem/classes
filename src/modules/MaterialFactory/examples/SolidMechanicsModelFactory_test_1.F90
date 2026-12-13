!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SolidMechanicsModelFactory allocates a LinearElasticModel_

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE LinearPoroElasticModel_Class, ONLY: LinearPoroElasticModel_
USE MaterialFactory, ONLY: SolidMechanicsModelFactory
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: the name LinearElasticModel gives a LinearElasticModel_
BLOCK
  CLASS(AbstractSolidMechanicsModel_), POINTER :: model
  model => SolidMechanicsModelFactory("LinearElasticModel")
  CALL OK(ASSOCIATED(model), "LinearElasticModel: associated")
  CALL OK(IsLinearElastic(model), "LinearElasticModel: dynamic type")
  DEALLOCATE (model)
END BLOCK

! Test 2: the name is not case-sensitive
BLOCK
  CLASS(AbstractSolidMechanicsModel_), POINTER :: model
  model => SolidMechanicsModelFactory("linearelasticmodel")
  CALL OK(IsLinearElastic(model), "lower case name: dynamic type")
  DEALLOCATE (model)
END BLOCK

CONTAINS

! Returns true if the dynamic type is exactly LinearElasticModel_
FUNCTION IsLinearElastic(obj) RESULT(ans)
  CLASS(AbstractSolidMechanicsModel_), INTENT(IN) :: obj
  LOGICAL :: ans
  ans = .FALSE.
  SELECT TYPE (obj)
  TYPE IS (LinearElasticModel_)
    ans = .TRUE.
  TYPE IS (LinearPoroElasticModel_)
    ans = .FALSE.
  END SELECT
END FUNCTION IsLinearElastic

END PROGRAM main
