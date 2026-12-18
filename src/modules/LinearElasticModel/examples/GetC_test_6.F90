!> author: Shion Shimizu
! date: 2026-12-18
! summary: GetC with a spatial dimension other than 1, 2 or 3
!
! GetC fills C for nsd = 1, 2 or 3. Any other nsd is a user error: a
! debug build raises one error. C is not changed. A release build does
! not check nsd.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModelUtility, ONLY: GetC
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: one = 1
#else
INTEGER(I4B), PARAMETER :: one = 0
#endif

REAL(DFP) :: C(6, 6)
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

C = -1.0_DFP
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL GetC(C=C, E=2.5_DFP, nu=0.25_DFP, nsd=4)

! Test 1: one error in a debug build
CALL OK(e%GetCounter(EXCEPTION_ERROR) - nerr .EQ. one, "nsd = 4: error")

! Test 2: C is not changed
CALL OK(ALL(C .EQ. -1.0_DFP), "nsd = 4: C unchanged")

CALL e%SetStopOnError(math%yes)

END PROGRAM main
