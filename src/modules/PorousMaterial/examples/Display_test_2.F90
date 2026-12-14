!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display vectors of porous materials
!
! PorousMaterialDisplay has two vector versions:
!
! - obj_Display_Vector, for TYPE(PorousMaterial_) obj(:). It displays
!   each entry with the message msg(ii):.
! - obj_Display_Ptr_Vector, for TYPE(PorousMaterialPointer_) obj(:).
!   It writes msg, then for each entry the line
!   msg(ii) ASSOCIATED: TRUE or FALSE, then the material if associated.
!
! The test writes to a scratch file and reads the lines.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE PorousMaterial_Class, ONLY: AddPorousMaterial
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE PorousMaterial_Class, ONLY: PorousMaterialDeallocate
USE PorousMaterial_Class, ONLY: PorousMaterialDisplay
USE PorousMaterial_Class, ONLY: PorousMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(80) :: lines(200)
INTEGER(I4B) :: n, iunit

CALL e%SetQuietMode(math%yes)

! Test 1: vector of materials
BLOCK
  TYPE(PorousMaterial_), ALLOCATABLE :: obj(:)
  ALLOCATE (obj(2))
  CALL obj(1)%Initiate(name="sand")
  CALL obj(2)%Initiate(name="clay")

  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL PorousMaterialDisplay(obj=obj, msg="mat", unitNo=iunit)
  CALL ReadLines(iunit, lines, n)

  CALL OK(FindLine(lines, n, "mat(1):") .GT. 0, &
          "Display_Vector: message of entry 1")
  CALL OK(FindLine(lines, n, "mat(2):") .GT. 0, &
          "Display_Vector: message of entry 2")
  CALL OK(FindLine(lines, n, "name: sand") .LT. &
          FindLine(lines, n, "name: clay"), &
          "Display_Vector: entries in order")
  CALL PorousMaterialDeallocate(obj)
END BLOCK

! Test 2: vector of pointers
BLOCK
  TYPE(PorousMaterialPointer_), ALLOCATABLE :: obj(:)
  ALLOCATE (obj(2))
  CALL AddPorousMaterial(obj=obj, tMaterials=2, materialNo=1, &
                         materialName="PorousMaterial")
  CALL obj(1)%ptr%Initiate(name="sand")

  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL PorousMaterialDisplay(obj=obj, msg="mats", unitNo=iunit)
  CALL ReadLines(iunit, lines, n)

  CALL OK(lines(1) .EQ. "mats", "Display_Ptr_Vector: message")
  CALL OK(FindLine(lines, n, "mats(1) ASSOCIATED: TRUE") .GT. 0, &
          "Display_Ptr_Vector: entry 1 associated")
  CALL OK(FindLine(lines, n, "mats(2) ASSOCIATED: FALSE") .GT. 0, &
          "Display_Ptr_Vector: entry 2 null")
  CALL OK(FindLine(lines, n, "name: sand") .GT. 0, &
          "Display_Ptr_Vector: material of entry 1")
  CALL PorousMaterialDeallocate(obj)
END BLOCK

CONTAINS

! Reads all lines of an open unit from the start, then closes it
SUBROUTINE ReadLines(aunit, buf, nline)
  INTEGER(I4B), INTENT(IN) :: aunit
  CHARACTER(80), INTENT(OUT) :: buf(:)
  INTEGER(I4B), INTENT(OUT) :: nline
  CHARACTER(80) :: line, iomsg
  INTEGER(I4B) :: ios

  REWIND (aunit)
  buf = ""
  nline = 0
  readLoop: DO
    READ (aunit, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    nline = nline + 1
    IF (nline .LE. SIZE(buf)) buf(nline) = line
  END DO readLoop
  CLOSE (aunit)
END SUBROUTINE ReadLines

! Returns the index of the first line equal to text, or 0
FUNCTION FindLine(buf, nline, text) RESULT(ans)
  CHARACTER(80), INTENT(IN) :: buf(:)
  INTEGER(I4B), INTENT(IN) :: nline
  CHARACTER(*), INTENT(IN) :: text
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: ii

  ans = 0
  DO ii = 1, MIN(nline, SIZE(buf))
    IF (buf(ii) .EQ. text) THEN
      ans = ii
      RETURN
    END IF
  END DO
END FUNCTION FindLine

END PROGRAM main
