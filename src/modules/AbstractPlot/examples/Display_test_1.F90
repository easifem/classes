!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: AbstractPlot Display is deferred; a child implements it
!
! AbstractPlot_ is abstract and Display is a deferred binding: a child
! type must implement it, or the child does not compile. MyPlot_Class.F90
! defines MyPlot_, whose Display writes msg and "my plot".
! A call through a CLASS(AbstractPlot_) pointer runs it. The test
! writes to a text file and reads it back.

PROGRAM main
USE AbstractPlot_Class, ONLY: AbstractPlot_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE MyPlot_Class, ONLY: MyPlot_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Display_test_1_out.txt"
TYPE(MyPlot_), TARGET :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Display through a CLASS(AbstractPlot_) pointer runs the
! Display of the child
BLOCK
  CLASS(AbstractPlot_), POINTER :: plot
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)

  plot => obj

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL plot%Display(msg="plot: ", unitno=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  CALL OK(SIZE(lines) .GE. 1, "Display writes a line")
  CALL OK(INDEX(lines(1)%chars(), "plot: my plot") .GT. 0, &
          "Display of the child is called")
  NULLIFY (plot)
END BLOCK

END PROGRAM main
