!> author: Shion Shimizu
! date: 2026-12-18
! summary: The plane flag routines raise [START] and [END]
!
! In a debug build every routine raises a [START] and an [END]
! information message. The test counts the information messages of
! SetPlaneStress, SetPlaneStrain, isPlaneStress and isPlaneStrain: two
! for each call in a debug build, none in a release build. The test uses
! LinearElasticModel_ through a CLASS(AbstractSolidMechanicsModel_)
! pointer; the model does not override these routines.

PROGRAM main
USE AbstractSolidMechanicsModel_Class, ONLY: AbstractSolidMechanicsModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE GlobalData, ONLY: I4B, LGT
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: nmsg = 2
#else
INTEGER(I4B), PARAMETER :: nmsg = 0
#endif

TYPE(LinearElasticModel_), TARGET :: model
CLASS(AbstractSolidMechanicsModel_), POINTER :: obj
INTEGER(I4B) :: ninfo
LOGICAL(LGT) :: abool

CALL e%SetQuietMode(math%yes)

obj => model

! Test 1: SetPlaneStress
ninfo = e%GetCounter(EXCEPTION_INFORMATION)
CALL obj%SetPlaneStress(math%yes)
ninfo = e%GetCounter(EXCEPTION_INFORMATION) - ninfo
CALL OK(ninfo .EQ. nmsg, "SetPlaneStress raises [START] and [END]")

! Test 2: SetPlaneStrain
ninfo = e%GetCounter(EXCEPTION_INFORMATION)
CALL obj%SetPlaneStrain(math%yes)
ninfo = e%GetCounter(EXCEPTION_INFORMATION) - ninfo
CALL OK(ninfo .EQ. nmsg, "SetPlaneStrain raises [START] and [END]")

! Test 3: isPlaneStress
ninfo = e%GetCounter(EXCEPTION_INFORMATION)
abool = obj%isPlaneStress()
ninfo = e%GetCounter(EXCEPTION_INFORMATION) - ninfo
CALL OK(ninfo .EQ. nmsg .AND. .NOT. abool, &
        "isPlaneStress raises [START] and [END]")

! Test 4: isPlaneStrain
ninfo = e%GetCounter(EXCEPTION_INFORMATION)
abool = obj%isPlaneStrain()
ninfo = e%GetCounter(EXCEPTION_INFORMATION) - ninfo
CALL OK(ninfo .EQ. nmsg .AND. abool, &
        "isPlaneStrain raises [START] and [END]")

obj => NULL()
END PROGRAM main
