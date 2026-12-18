!> author: Shion Shimizu
! date: 2026-12-18
! summary: Display of a material that is not initiated ends with [END]
!
! In a debug build every routine raises a [START] and an [END]
! information message, also before an early RETURN. Display returns
! early for a material that is not initiated. The test counts the
! information messages of that call: two ([START] and [END]) in a debug
! build, none in a release build. The output goes to a scratch file.

PROGRAM main
USE AbstractMaterial_Class, ONLY: AbstractMaterial_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(AbstractMaterial_) :: TestMaterial_
END TYPE TestMaterial_

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: nmsg = 2
#else
INTEGER(I4B), PARAMETER :: nmsg = 0
#endif

TYPE(TestMaterial_) :: obj
INTEGER(I4B) :: unitNo, ninfo

CALL e%SetQuietMode(math%yes)

OPEN (newunit=unitNo, status="scratch", action="readwrite")
ninfo = e%GetCounter(EXCEPTION_INFORMATION)
CALL obj%Display(msg="material", unitNo=unitNo)
ninfo = e%GetCounter(EXCEPTION_INFORMATION) - ninfo
CLOSE (unitNo)

! Test 1: [START] and [END] in a debug build
CALL OK(ninfo .EQ. nmsg, "not initiated: [START] and [END]")

END PROGRAM main
