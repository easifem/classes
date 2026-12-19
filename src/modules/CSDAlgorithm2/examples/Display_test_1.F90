!> author: Shion Shimizu
! date: 2026-12-17
! summary: Display of CSDAlgorithm2_
!
! Display writes the message, the parameters and the coefficients to a
! unit. The test writes to a text file and reads it back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CSDAlgorithm2_Class, ONLY: CSDAlgorithm2_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "./Display_test_1_out.txt"
TYPE(CSDAlgorithm2_) :: obj
TYPE(TxtFile_) :: afile
TYPE(String), ALLOCATABLE :: lines(:)

CALL e%SetQuietMode(math%yes)

CALL obj%NewmarkBetaMethod()
CALL obj%Initiate(dt=0.1_DFP)

CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
CALL afile%OPEN()
CALL obj%Display("CSDAlgorithm2 test", unitno=afile%GetUnitNo())
CALL afile%DEALLOCATE()
CALL ReadBack()

! Test 1: the first line is the message
BLOCK
  CALL OK(TRIM(lines(1)%chars()) .EQ. "CSDAlgorithm2 test", &
          "first line is msg")
END BLOCK

! Test 2: the name, beta and tanmat are displayed
BLOCK
  CALL OK(HasLine("name:"), "name is displayed")
  CALL OK(HasLine("beta:"), "beta is displayed")
  CALL OK(HasLine("substep 1 tanmat:"), &
          "tanmat is displayed")
END BLOCK

! Test 3: an INTENT(IN) object can be displayed
BLOCK
  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL Show(obj, afile%GetUnitNo())
  CALL afile%DEALLOCATE()
  CALL ReadBack()
  CALL OK(HasLine("substep 1 tanmat:"), &
          "Display of an INTENT(IN) object")
END BLOCK

CONTAINS

! Displays an object that the routine cannot change
SUBROUTINE Show(algo, iunit)
  TYPE(CSDAlgorithm2_), INTENT(IN) :: algo
  INTEGER(I4B), INTENT(IN) :: iunit

  CALL algo%Display("CSDAlgorithm2 test", unitno=iunit)
END SUBROUTINE Show

! Reads the output file into lines and deletes the file
SUBROUTINE ReadBack()
  TYPE(TxtFile_) :: infile

  CALL infile%Initiate(filename=fname, status="OLD", action="READ")
  CALL infile%OPEN()
  CALL infile%READ(val=lines)
  CALL infile%DEALLOCATE(Delete=math%yes)
END SUBROUTINE ReadBack

! True if a line of the output starts with key
FUNCTION HasLine(key) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: key
  LOGICAL(LGT) :: ans

  INTEGER(I4B) :: ii

  ans = .FALSE.
  lineLoop: DO ii = 1, SIZE(lines)
    IF (INDEX(ADJUSTL(lines(ii)%chars()), key) .EQ. 1) THEN
      ans = .TRUE.
      EXIT lineLoop
    END IF
  END DO lineLoop
END FUNCTION HasLine

END PROGRAM main
