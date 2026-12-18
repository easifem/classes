!> author: Shion Shimizu
! date: 2026-12-18
! summary: Display a material model that is INTENT(IN)
!
! Display only reads the model, so its `obj` is `INTENT(IN)`, in
! AbstractMaterialModel_ and in the overrides of the child classes. The
! test shows a LinearElasticModel_ through a routine whose dummy
! argument is `CLASS(AbstractMaterialModel_), INTENT(IN)`. The call
! dispatches to the override of the child. This does not compile when
! Display needs `INTENT(INOUT)`.

PROGRAM main
USE AbstractMaterialModel_Class, ONLY: AbstractMaterialModel_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "Display_test_2.txt"
TYPE(LinearElasticModel_) :: obj
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

CALL obj%SetName("linearElastic")
CALL obj%SetElasticParam(youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)

OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
CALL ShowReadOnly(obj, unitNo)
CLOSE (unitNo)

! Test 1: the message and the name are printed
CALL OK(CountLines(outFile, "read-only model") .GE. 1, "message printed")
CALL OK(CountLines(outFile, "linearElastic") .GE. 1, "name printed")

! Test 2: the override of the child prints its parameters
CALL OK(CountLines(outFile, "shearModulus") .GE. 1, &
        "child override is called")

CALL obj%DEALLOCATE()

OPEN (newunit=unitNo, file=outFile, status="old", action="readwrite")
CLOSE (unitNo, status="delete")

CONTAINS

! Display a model that the routine may not change
SUBROUTINE ShowReadOnly(model, unitNo)
  CLASS(AbstractMaterialModel_), INTENT(IN) :: model
  INTEGER(I4B), INTENT(IN) :: unitNo
  CALL model%Display(msg="read-only model", unitNo=unitNo)
END SUBROUTINE ShowReadOnly

! Number of lines of the file that contain substr
FUNCTION CountLines(filename, substr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filename, substr
  INTEGER(I4B) :: ans

  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iunit, iostat

  ans = 0
  OPEN (newunit=iunit, file=filename, status="old", action="read")
  read_loop: DO
    READ (iunit, "(A)", iostat=iostat, iomsg=iomsg) line
    IF (iostat .NE. 0) EXIT read_loop
    IF (INDEX(line, substr) .GT. 0) ans = ans + 1
  END DO read_loop
  CLOSE (iunit)
END FUNCTION CountLines

END PROGRAM main
