!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find interface blocks with SearchProcedures
!
! The test writes a file with an INTERFACE block and an ABSTRACT
! INTERFACE block. It searches for the blocks in order.
!
! The tests check that:
!
! - INTERFACE gives caseType 1 and ABSTRACT INTERFACE gives caseType 2,
! - END INTERFACE is not taken as the start of a block, and after the
!   last block isFound is false.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FortranModuleFile_Class, ONLY: FortranModuleFile_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = "SearchProcedures_test_1.txt"
CHARACTER(32), PARAMETER :: sample(8) = [CHARACTER(32) :: &
  & "INTERFACE", &
  & "  MODULE SUBROUTINE a()", &
  & "  END SUBROUTINE a", &
  & "END INTERFACE", &
  & "ABSTRACT INTERFACE", &
  & "  SUBROUTINE b()", &
  & "  END SUBROUTINE b", &
  & "END INTERFACE"]

TYPE(FortranModuleFile_) :: obj
TYPE(String) :: aline
INTEGER(I4B) :: lineLoc, numLineRead, caseType
LOGICAL(LGT) :: isFound

CALL e%SetQuietMode(math%yes)

CALL WriteSample(fname)
CALL obj%Initiate(filename=fname, status="OLD")
CALL obj%OPEN()
lineLoc = 0

! Test 1: INTERFACE
BLOCK
  CALL obj%SearchProcedures(aline=aline, lineLoc=lineLoc, &
                            numLineRead=numLineRead, isFound=isFound, &
                            caseType=caseType)
  CALL OK(isFound .AND. caseType .EQ. 1, "INTERFACE gives caseType 1")
  CALL OK(lineLoc .EQ. 1, "INTERFACE lineLoc")
END BLOCK

! Test 2: ABSTRACT INTERFACE
BLOCK
  CALL obj%SearchProcedures(aline=aline, lineLoc=lineLoc, &
                            numLineRead=numLineRead, isFound=isFound, &
                            caseType=caseType)
  CALL OK(isFound .AND. caseType .EQ. 2, &
          "ABSTRACT INTERFACE gives caseType 2")
  CALL OK(aline%chars() .EQ. "ABSTRACT INTERFACE" .AND. lineLoc .EQ. 5, &
          "ABSTRACT INTERFACE line and lineLoc")
END BLOCK

! Test 3: no more blocks
BLOCK
  CALL obj%SearchProcedures(aline=aline, lineLoc=lineLoc, &
                            numLineRead=numLineRead, isFound=isFound, &
                            caseType=caseType)
  CALL OK(.NOT. isFound, "no more blocks: isFound is false")
END BLOCK

CALL obj%DEALLOCATE(delete=math%yes)

CONTAINS

!----------------------------------------------------------------------------
!                                                                WriteSample
!----------------------------------------------------------------------------

! Write the sample lines to a text file
SUBROUTINE WriteSample(filename)
  CHARACTER(*), INTENT(IN) :: filename
  INTEGER(I4B) :: iunit, ii

  OPEN (newunit=iunit, file=filename, status="replace", action="write")
  DO ii = 1, SIZE(sample)
    WRITE (iunit, "(A)") TRIM(sample(ii))
  END DO
  CLOSE (iunit)
END SUBROUTINE WriteSample

END PROGRAM main
