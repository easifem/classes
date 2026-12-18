!> author: Shion Shimizu
! date: 2026-12-18
! summary: Unstable and undefined parameters of the generalized-alpha method
!
! In a debug build, GeneralizedAlphaMethod checks its parameters:
!
!- rhoInf = -1 divides by zero, and alphaF >= 1 removes the stiffness
!  from the tangent or changes its sign: one error each.
!- rhoInf outside [0, 1], or parameters that break the condition of
!  unconditional stability, alphaM <= alphaF <= 1/2 and
!  beta >= 1/4 + (alphaF - alphaM)/2: one warning each. The step can
!  still be computed, and such values may be chosen on purpose.
!
! The defaults for rhoInf in [0, 1] raise nothing. A release build does
! not check the parameters, as the classes convention says.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE ExceptionHandler_Class, ONLY: EXCEPTION_WARNING
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: one = 1
#else
INTEGER(I4B), PARAMETER :: one = 0
#endif

TYPE(SDAlgorithm2_) :: obj
INTEGER(I4B) :: nerr, nwarn

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: rhoInf = -1 is an error
CALL Count(rhoInf=-1.0_DFP)
CALL OK(nerr .EQ. one .AND. nwarn .EQ. 0, "rhoInf = -1: one error")

! Test 2: alphaF = 1 is an error
CALL Count(alphaF=1.0_DFP)
CALL OK(nerr .EQ. one .AND. nwarn .EQ. 0, "alphaF = 1: one error")

! Test 3: rhoInf = 2 is a warning, not an error
CALL Count(rhoInf=2.0_DFP)
CALL OK(nerr .EQ. 0 .AND. nwarn .EQ. one, "rhoInf = 2: one warning")

! Test 4: rhoInf = -0.5 is a warning
CALL Count(rhoInf=-0.5_DFP)
CALL OK(nerr .EQ. 0 .AND. nwarn .EQ. one, "rhoInf = -0.5: one warning")

! Test 5: alphaM > alphaF breaks the stability condition
CALL Count(alphaM=0.6_DFP, alphaF=0.4_DFP)
CALL OK(nerr .EQ. 0 .AND. nwarn .EQ. one, &
        "alphaM > alphaF: one warning")

! Test 6: alphaF > 1/2 breaks the stability condition
CALL Count(alphaM=0.5_DFP, alphaF=0.7_DFP)
CALL OK(nerr .EQ. 0 .AND. nwarn .EQ. one, &
        "alphaF > 1/2: one warning")

! Test 7: a small beta breaks the stability condition
CALL Count(rhoInf=0.5_DFP, beta=0.1_DFP)
CALL OK(nerr .EQ. 0 .AND. nwarn .EQ. one, "beta too small: one warning")

! Test 8: the defaults for rhoInf = 0, 0.8 and 1 raise nothing
CALL Count(rhoInf=0.0_DFP)
CALL OK(nerr .EQ. 0 .AND. nwarn .EQ. 0, "rhoInf = 0: nothing")
CALL Count()
CALL OK(nerr .EQ. 0 .AND. nwarn .EQ. 0, "rhoInf = 0.8: nothing")
CALL Count(rhoInf=1.0_DFP)
CALL OK(nerr .EQ. 0 .AND. nwarn .EQ. 0, "rhoInf = 1: nothing")

CALL obj%DEALLOCATE()
CALL e%SetStopOnError(math%yes)

CONTAINS

! Calls GeneralizedAlphaMethod and counts the new errors and warnings
SUBROUTINE Count(rhoInf, alphaM, alphaF, beta)
  REAL(DFP), OPTIONAL, INTENT(IN) :: rhoInf, alphaM, alphaF, beta

  nerr = e%GetCounter(EXCEPTION_ERROR)
  nwarn = e%GetCounter(EXCEPTION_WARNING)
  CALL obj%GeneralizedAlphaMethod(rhoInf=rhoInf, alphaM=alphaM, &
                                  alphaF=alphaF, beta=beta)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  nwarn = e%GetCounter(EXCEPTION_WARNING) - nwarn
END SUBROUTINE Count

END PROGRAM main
