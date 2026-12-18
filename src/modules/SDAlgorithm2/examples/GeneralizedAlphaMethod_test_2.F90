!> author: Shion Shimizu
! date: 2026-12-18
! summary: Wrong parameters of the generalized-alpha method
!
! rhoInf must be in [0, 1], and alphaM and alphaF must be less than 1.
! These values are user input, so a wrong value raises one error in
! every build. Valid values raise no error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(SDAlgorithm2_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: rhoInf = 2 is out of [0, 1]
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%GeneralizedAlphaMethod(rhoInf=2.0_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 1, "rhoInf = 2: one error")

! Test 2: rhoInf = -0.5 is out of [0, 1]
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%GeneralizedAlphaMethod(rhoInf=-0.5_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 1, "rhoInf = -0.5: one error")

! Test 3: alphaM = 1 is not less than 1
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%GeneralizedAlphaMethod(alphaM=1.0_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 1, "alphaM = 1: one error")

! Test 4: alphaF = 1.5 is not less than 1
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%GeneralizedAlphaMethod(alphaF=1.5_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 1, "alphaF = 1.5: one error")

! Test 5: the limits rhoInf = 0 and rhoInf = 1 are valid
nerr = e%GetCounter(EXCEPTION_ERROR)
CALL obj%GeneralizedAlphaMethod(rhoInf=0.0_DFP)
CALL obj%GeneralizedAlphaMethod(rhoInf=1.0_DFP)
nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
CALL OK(nerr .EQ. 0, "rhoInf = 0 and 1: no error")

CALL obj%DEALLOCATE()
CALL e%SetStopOnError(math%yes)

END PROGRAM main
