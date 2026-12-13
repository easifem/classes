!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and query the plane-strain flag of a solid model
!
! AbstractSolidMechanicsModel_ is abstract, so the test uses its child
! LinearElasticModel_ through a CLASS(AbstractSolidMechanicsModel_)
! pointer. SetPlaneStrain only sets the flag; it does not change the
! elasticity matrix of the model.
!
! The tests check that:
!
! - the flag is false by default,
! - SetPlaneStrain(.TRUE.) makes isPlaneStrain true,
! - SetPlaneStrain(.FALSE.) makes isPlaneStrain false again.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinearElasticModel_), TARGET :: model
CLASS(AbstractSolidMechanicsModel_), POINTER :: obj

CALL e%SetQuietMode(math%yes)

obj => model

! Test 1: default value
CALL OK(.NOT. obj%isPlaneStrain(), "default is false")

! Test 2: set to true
CALL obj%SetPlaneStrain(math%yes)
CALL OK(obj%isPlaneStrain(), "SetPlaneStrain(.TRUE.)")

! Test 3: set back to false
CALL obj%SetPlaneStrain(math%no)
CALL OK(.NOT. obj%isPlaneStrain(), "SetPlaneStrain(.FALSE.)")

obj => NULL()
END PROGRAM main
