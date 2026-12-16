!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Total quadrature points of conflicting and read-only options
!
! The options must use an order or a number of points, not both. Debug
! builds report an error when isOrder and isNips are both true.
! SetStopOnError lets the program go on, so the test can count the
! errors. The function does not change the options, so it also works on
! an INTENT(IN) object.

PROGRAM main
USE BaseType, ONLY: elemopt => TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE QuadratureOpt_Class, ONLY: QuadratureOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(isHomogeneous=math%yes, nips=[3, 3, 3], &
                  topoType=elemopt%line, nsd=1, xidim=1)

! Test 1: the options are an INTENT(IN) argument
BLOCK
  CALL OK(CountPoints(obj) .EQ. 3, &
          "GetTotalQuadraturePoints: INTENT(IN) object")
END BLOCK

! Test 2: one flag is true, no error
BLOCK
  INTEGER(I4B) :: nerr, nips
  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  nips = obj%GetTotalQuadraturePoints()
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL e%SetStopOnError(math%yes)
  CALL OK(nerr .EQ. 0 .AND. nips .EQ. 3, &
          "GetTotalQuadraturePoints: no error for valid options")
END BLOCK

#ifdef DEBUG_VER
! Test 3: both flags are true, one error in debug builds
BLOCK
  INTEGER(I4B) :: nerr, nips
  CALL obj%SetParam(isOrder=math%yes, isNips=math%yes)
  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  nips = obj%GetTotalQuadraturePoints()
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL e%SetStopOnError(math%yes)
  CALL OK(nerr .EQ. 1, "GetTotalQuadraturePoints: both flags, error")
  CALL OK(nips .EQ. 3, "GetTotalQuadraturePoints: both flags, nips wins")
END BLOCK
#endif

CALL obj%DEALLOCATE()

CONTAINS

! Return the number of points of read-only options.
FUNCTION CountPoints(opt) RESULT(ans)
  TYPE(QuadratureOpt_), INTENT(IN) :: opt
  !! quadrature options
  INTEGER(I4B) :: ans
  !! number of points
  ans = opt%GetTotalQuadraturePoints()
END FUNCTION CountPoints

END PROGRAM main
