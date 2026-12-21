!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Name of a solid mechanics model
!
! GetSolidMechanicsModelName gives a name from which the factory creates
! a model of the same type.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MaterialFactory, ONLY: GetSolidMechanicsModelName
USE MaterialFactory, ONLY: PoroMechanicsModelFactory
USE MaterialFactory, ONLY: SolidMechanicsModelFactory
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(AbstractSolidMechanicsModel_), POINTER :: model, model2

CALL e%SetQuietMode(math%yes)

! Test 1 to 6: the models of SolidMechanicsModelFactory
CALL CheckName("linearElastic")
CALL CheckName("linearPoroElastic")
CALL CheckName("J2")
CALL CheckName("druckerPrager")
CALL CheckName("mohrCoulomb")
CALL CheckName("camClay")

! Test 7: PoroMechanicsModelFactory knows the poroelastic model
model => PoroMechanicsModelFactory("linearPoroElasticModel")
model2 => PoroMechanicsModelFactory(GetSolidMechanicsModelName(model))
CALL OK(ASSOCIATED(model2), "PoroMechanicsModelFactory")
IF (ASSOCIATED(model2)) DEALLOCATE (model2)
DEALLOCATE (model)

CONTAINS

! Create a model, get its name and create a second model from the name
SUBROUTINE CheckName(name)
  CHARACTER(*), INTENT(IN) :: name
  !! any name of the model that the factory knows

  model => SolidMechanicsModelFactory(name)
  model2 => SolidMechanicsModelFactory(GetSolidMechanicsModelName(model))
  CALL OK(SAME_TYPE_AS(model, model2), name)
  IF (ASSOCIATED(model2)) DEALLOCATE (model2)
  DEALLOCATE (model)
END SUBROUTINE CheckName

END PROGRAM main
