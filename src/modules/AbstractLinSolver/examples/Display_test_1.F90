!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a linear solver
!
! AbstractLinSolver_ is abstract, so the test uses LinSolver_. For a
! solver that is not initiated, Display prints the message and
! "isInitiated". For an initiated solver it prints the options and the
! run data, for example "verbosity" and "amat is ASSOCIATED".
! The output goes to a scratch file that the test reads back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinSolver_Class, ONLY: LinSolver_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractLinSolver_test.toml"
TYPE(LinSolver_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a solver that is not initiated
BLOCK
  CALL OK(HasText("isInitiated"), "not initiated: isInitiated")
  CALL OK(.NOT. HasText("verbosity"), "not initiated: no verbosity")
END BLOCK

! Test 2: an initiated solver
BLOCK
  CALL obj%ImportFromToml(tomlName="linSolver", filename=tomlFileName)
  CALL OK(HasText("verbosity"), "initiated: verbosity")
  CALL OK(HasText("amat is ASSOCIATED"), "initiated: amat")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! True if the output of Display has a line that contains text
FUNCTION HasText(text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: unitNo, ios
  CHARACTER(256) :: line, iomsg

  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="solver", unitno=unitNo)
  REWIND (unitNo)

  ans = .FALSE.
  readLoop: DO
    READ (unitNo, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, text) .GT. 0) ans = .TRUE.
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION HasText

END PROGRAM main
