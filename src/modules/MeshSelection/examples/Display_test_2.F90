!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing MeshSelectionDisplay for vectors of MeshSelection_
!
! MeshSelectionDisplay writes msg, then each item with the message
! msg(i). For a vector of pointers it also writes if each pointer is
! associated.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MeshSelection_Class, ONLY: MeshSelection_
USE MeshSelection_Class, ONLY: MeshSelectionDeallocate
USE MeshSelection_Class, ONLY: MeshSelectionDisplay
USE MeshSelection_Class, ONLY: MeshSelectionPointer_
USE MeshSelection_Class, ONLY: MeshSelectionReallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

! Test 1: vector of MeshSelection_, each item has its own message
BLOCK
  TYPE(MeshSelection_), ALLOCATABLE :: vec(:)

  CALL MeshSelectionReallocate(vec, 2_I4B)
  CALL vec(1)%Initiate()
  CALL vec(1)%Add(dim=2, meshID=[1])

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL MeshSelectionDisplay(vec, "sel", unitNo=unitNo)
  CALL OK(CountLines(unitNo, "sel(1)") .GE. 1, "vector: item 1")
  CALL OK(CountLines(unitNo, "sel(2)") .GE. 1, "vector: item 2")
  CALL OK(CountLines(unitNo, "SurfaceMeshID : ") .GE. 1, &
          "vector: data of item 1")
  CLOSE (unitNo)

  CALL MeshSelectionDeallocate(vec)
END BLOCK

! Test 2: vector of pointers, an empty pointer is reported
BLOCK
  TYPE(MeshSelectionPointer_), ALLOCATABLE :: pvec(:)
  TYPE(MeshSelection_), TARGET :: sel

  CALL sel%Initiate()
  CALL MeshSelectionReallocate(pvec, 2_I4B)
  pvec(1)%ptr => sel

  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL MeshSelectionDisplay(pvec, "ptr", unitNo=unitNo)
  CALL OK(CountLines(unitNo, "ptr(1) ASSOCIATED") .EQ. 1, &
          "pointer: item 1 state")
  CALL OK(CountLines(unitNo, "ptr(2) ASSOCIATED") .EQ. 1, &
          "pointer: item 2 state")
  CALL OK(CountLines(unitNo, "ptr(2): ") .EQ. 0, &
          "pointer: empty item is not displayed")
  CLOSE (unitNo)

  pvec(1)%ptr => NULL()
  DEALLOCATE (pvec)
  CALL sel%DEALLOCATE()
END BLOCK

CONTAINS

!> Returns the number of lines in unit iunit which contain text
FUNCTION CountLines(iunit, text) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans

  CHARACTER(256) :: line, msg
  INTEGER(I4B) :: ios

  ans = 0
  REWIND (iunit)
  lines: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=msg) line
    IF (ios .NE. 0) EXIT lines
    IF (INDEX(line, text) .GT. 0) ans = ans + 1
  END DO lines
END FUNCTION CountLines

END PROGRAM main
