!> author: Shion Shimizu
! date: 2026-12-26
! summary: SDAlgorithm2Factory with unknown and short names
!
! The factory compares the first four characters of the name. A shorter
! name, also an empty one, is padded with blanks and is not read past
! its end. Unknown names give a result that is not associated, and a
! debug build raises one error for each.

PROGRAM main
USE AbstractSingleStepSDAlgorithm2_Class, ONLY: &
  AbstractSingleStepSDAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: I4B
USE SDAlgorithm2FactoryUtility, ONLY: SDAlgorithm2Factory
USE Test_Method, ONLY: OK
IMPLICIT NONE

#ifdef DEBUG_VER
INTEGER(I4B), PARAMETER :: expectedErrors = 1
#else
INTEGER(I4B), PARAMETER :: expectedErrors = 0
#endif

CHARACTER(5), PARAMETER :: names(5) = ["     ", "N    ", "NEW  ", &
                                       "Wrong", "TDG  "]
INTEGER(I4B), PARAMETER :: lens(5) = [0, 1, 3, 5, 3]
CLASS(AbstractSingleStepSDAlgorithm2_), POINTER :: obj
INTEGER(I4B) :: ii
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: names of length 0 to 3 and unknown names
DO ii = 1, SIZE(names)
  obj => NULL()
  nerr = e%GetCounter(EXCEPTION_ERROR)
  obj => SDAlgorithm2Factory(name=names(ii) (1:lens(ii)))
  nerr = e%GetCounter(EXCEPTION_ERROR) - nerr
  CALL OK(nerr .EQ. expectedErrors, "name '"//names(ii) (1:lens(ii))// &
          "': one error in debug")
  CALL OK(.NOT. ASSOCIATED(obj), "name '"//names(ii) (1:lens(ii))// &
          "': not associated")
END DO

CALL e%SetStopOnError(math%yes)

END PROGRAM main
