!> author: Shion Shimizu
! date: 2026-12-18
! summary: Initiate and ImportFromToml of SDAlgorithm2_ with wrong input
!
! These inputs would divide by zero or give no method. In a debug build
! each one raises exactly one error, and Initiate leaves the object not
! initiated. A release build does not check the input, as the classes
! convention says: it raises no error.
!
!- dt = 0 and dt < 0
!- beta = 0 in the u-form
!- theta = 0 (collocation)
!- an unknown methodName in a toml table
!
! beta = 0 in the a-form is a valid explicit method and raises no error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE SDAlgorithm2_Class, ONLY: SDAlgorithm2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
LOGICAL(LGT), PARAMETER :: isDebug = .TRUE.
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
LOGICAL(LGT), PARAMETER :: isDebug = .FALSE.
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

CHARACTER(*), PARAMETER :: filename = "Initiate_test_3.toml"
TYPE(SDAlgorithm2_) :: obj
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: dt = 0
BLOCK
  CALL obj%NewmarkBetaMethod()
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(dt=0.0_DFP)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "dt = 0: one error in debug")
  CALL OK((.NOT. obj%IsInitiated()) .OR. (.NOT. isDebug), &
          "dt = 0: not initiated in debug")
END BLOCK

! Test 2: dt < 0
BLOCK
  CALL obj%NewmarkBetaMethod()
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(dt=-0.1_DFP)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "dt < 0: one error in debug")
END BLOCK

! Test 3: beta = 0 in the u-form
BLOCK
  CALL obj%NewmarkBetaMethod(beta=0.0_DFP, FORM="U")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(dt=0.1_DFP)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "beta = 0, u-form: one error in debug")
  CALL OK((.NOT. obj%IsInitiated()) .OR. (.NOT. isDebug), &
          "beta = 0, u-form: not initiated in debug")
END BLOCK

! Test 4: beta = 0 in the a-form is valid
BLOCK
  CALL obj%NewmarkBetaMethod(beta=0.0_DFP, FORM="A")
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(dt=0.1_DFP)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. 0, "beta = 0, a-form: no error")
  CALL OK(obj%IsInitiated(), "beta = 0, a-form: initiated")
END BLOCK

! Test 5: theta = 0
BLOCK
  CALL obj%CollocationMethod(theta=0.0_DFP)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%Initiate(dt=0.1_DFP)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "theta = 0: one error in debug")
END BLOCK

! Test 6: unknown methodName
BLOCK
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%ImportFromToml(tomlName="unknown", filename=filename)
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "unknown methodName: one error in debug")
  CALL OK((.NOT. obj%IsInitiated()) .OR. (.NOT. isDebug), &
          "unknown methodName: not initiated in debug")
END BLOCK

CALL obj%DEALLOCATE()
CALL e%SetStopOnError(math%yes)

END PROGRAM main
