!> author: Shion Shimizu
! date: 2026-12-18
! summary: Plane stress and plane strain are never both true
!
! A 2D model is either plane stress or plane strain. Setting one flag
! to true clears the other. Setting a flag to false does not change the
! other flag. The test uses LinearElasticModel_ through a
! CLASS(AbstractSolidMechanicsModel_) pointer.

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

! Test 1: plane strain after plane stress clears plane stress
CALL obj%SetPlaneStress(math%yes)
CALL obj%SetPlaneStrain(math%yes)
CALL OK(obj%isPlaneStrain() .AND. .NOT. obj%isPlaneStress(), &
        "SetPlaneStrain(.TRUE.) clears plane stress")

! Test 2: plane stress after plane strain clears plane strain
CALL obj%SetPlaneStress(math%yes)
CALL OK(obj%isPlaneStress() .AND. .NOT. obj%isPlaneStrain(), &
        "SetPlaneStress(.TRUE.) clears plane strain")

! Test 3: setting a flag to false keeps the other flag
CALL obj%SetPlaneStrain(math%no)
CALL OK(obj%isPlaneStress() .AND. .NOT. obj%isPlaneStrain(), &
        "SetPlaneStrain(.FALSE.) keeps plane stress")

! Test 4: both false gives a 3D model
CALL obj%SetPlaneStress(math%no)
CALL OK(.NOT. (obj%isPlaneStress() .OR. obj%isPlaneStrain()), &
        "both false")

obj => NULL()
END PROGRAM main
