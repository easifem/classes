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
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "Display_test_2.txt"
TYPE(LinearElasticModel_) :: obj
TYPE(TxtFile_) :: afile

CALL e%SetQuietMode(math%yes)

CALL obj%SetName("linearElastic")
CALL obj%SetElasticParam(youngsModulus=2.5_DFP, poissonRatio=0.25_DFP)

CALL afile%Initiate(filename=outFile, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL ShowReadOnly(obj, afile%GetUnitNo())
CALL afile%DEALLOCATE()

! Test 1: the message and the name are printed
CALL OK(CountLines(outFile, "read-only model") .GE. 1, "message printed")
CALL OK(CountLines(outFile, "linearElastic") .GE. 1, "name printed")

! Test 2: the override of the child prints its parameters
CALL OK(CountLines(outFile, "shearModulus") .GE. 1, &
        "child override is called")

CALL obj%DEALLOCATE()

CALL afile%Initiate(filename=outFile, status="OLD", action="READ")
CALL afile%DEALLOCATE(Delete=math%yes)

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

  TYPE(TxtFile_) :: infile
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii

  CALL infile%Initiate(filename=filename, status="OLD", action="READ")
  CALL infile%OPEN()
  CALL infile%READ(val=lines)
  CALL infile%DEALLOCATE()

  ans = 0
  IF (.NOT. ALLOCATED(lines)) RETURN
  DO ii = 1, SIZE(lines)
    IF (INDEX(lines(ii)%chars(), substr) .GT. 0) ans = ans + 1
  END DO
END FUNCTION CountLines

END PROGRAM main
