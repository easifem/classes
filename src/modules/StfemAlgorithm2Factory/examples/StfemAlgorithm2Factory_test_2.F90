!> author: Shion Shimizu
! date: 2026-12-18
! summary: StfemAlgorithm2Factory with names shorter than three characters
!
! The factory compares the first three characters of the name. A shorter
! name, also an empty one, must not be read past its end. It is padded
! with blanks, so it is an unknown name: the result is not associated,
! and a debug build raises one error. The library is built with
! bounds checks in Debug, so a read past the end stops this program.

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE StfemAlgorithm2FactoryUtility, ONLY: StfemAlgorithm2Factory
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

CHARACTER(2), PARAMETER :: names(3) = ["  ", "U ", "VS"]
INTEGER(I4B), PARAMETER :: lens(3) = [0, 1, 2]
CLASS(AbstractStfemAlgorithm2_), POINTER :: obj
INTEGER(I4B) :: ii
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: names of length 0, 1 and 2 are unknown names
DO ii = 1, SIZE(names)
  obj => NULL()
  nerr = e%GetCounter(EXCEPTION_ERROR)
  obj => StfemAlgorithm2Factory(name=names(ii) (1:lens(ii)))
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "name '"//names(ii) (1:lens(ii))// &
          "': one error in debug")
  CALL OK(.NOT. ASSOCIATED(obj), "name '"//names(ii) (1:lens(ii))// &
          "': not associated")
END DO

CALL e%SetStopOnError(math%yes)

END PROGRAM main
