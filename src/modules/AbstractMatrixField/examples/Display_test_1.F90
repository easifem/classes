!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Display the content of an abstract matrix field
!
! AbstractMatrixFieldDisplay is the routine that child classes call
! before they display their own components. The test writes the
! output to a scratch file and checks that it holds the message, the
! preconditioner flag and the state of the FEDOF pointers. The matrix
! field is not initiated; only its FEDOF pointers are set.

PROGRAM main
USE AbstractMatrixField_Class, ONLY: AbstractMatrixFieldDisplay
USE AbstractMatrixField_Class, ONLY: AbstractMatrixFieldSetFEDOF
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDOF_Class, ONLY: FEDOFPointer_
USE MatrixField_Class, ONLY: MatrixField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MatrixField_) :: obj
TYPE(FEDOF_), TARGET :: fedofA, fedofB
TYPE(FEDOFPointer_), ALLOCATABLE :: rowPtrs(:)
CHARACTER(512) :: text
INTEGER :: unitNo

CALL e%SetQuietMode(math%yes)

ALLOCATE (rowPtrs(2))
rowPtrs(1)%ptr => fedofA
rowPtrs(2)%ptr => fedofB
CALL AbstractMatrixFieldSetFEDOF(obj=obj, rowFedof=fedofA, &
                                 rowFedofs=rowPtrs)

OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE", &
      form="FORMATTED")
CALL AbstractMatrixFieldDisplay(obj=obj, msg="Display_test_1", &
                                unitNo=unitNo)
text = ReadAll(unitNo)
CLOSE (unitNo)

! Test 1: the message is written first
BLOCK
  CALL OK(INDEX(text, "Display_test_1") .EQ. 1, "msg")
END BLOCK

! Test 2: preconditioner flag
BLOCK
  CALL OK(INDEX(text, "PmatInitiated") .GT. 0, "PmatInitiated")
END BLOCK

! Test 3: state of the FEDOF pointers
BLOCK
  CALL OK(INDEX(text, "rowFedof ASSOCIATED") .GT. 0, "rowFedof")
  CALL OK(INDEX(text, "colGeoFedof ASSOCIATED") .GT. 0, "colGeoFedof")
  CALL OK(INDEX(text, "SIZE(rowFedofs): 2") .GT. 0, "SIZE(rowFedofs)")
  CALL OK(INDEX(text, "colFedofs ALLOCATED") .GT. 0, "colFedofs")
END BLOCK

CALL obj%DEALLOCATE()
DEALLOCATE (rowPtrs)

CONTAINS

! Rewinds iunit and joins all its lines, separated by "|".
FUNCTION ReadAll(iunit) RESULT(ans)
  INTEGER, INTENT(IN) :: iunit
  CHARACTER(512) :: ans

  CHARACTER(256) :: line, iomsg
  INTEGER :: ios

  ans = ""
  REWIND (iunit)
  readLoop: DO
    READ (iunit, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    ans = TRIM(ans)//TRIM(ADJUSTL(line))//"|"
  END DO readLoop
END FUNCTION ReadAll
END PROGRAM main
