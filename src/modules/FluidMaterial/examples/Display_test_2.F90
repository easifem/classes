!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a vector and a pointer vector of fluid materials
!
! FluidMaterialDisplay prints each entry with the message
! msg//"(i): ". For a pointer vector it first prints whether each
! pointer is associated.
! The test writes to a scratch file and reads the lines back.
!
! The tests check:
!
! - each entry of a vector is printed with its index,
! - a pointer vector prints the associated status of each entry.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FluidMaterial_Class, ONLY: FluidMaterial_
USE FluidMaterial_Class, ONLY: FluidMaterialDeallocate
USE FluidMaterial_Class, ONLY: FluidMaterialDisplay
USE FluidMaterial_Class, ONLY: FluidMaterialPointer_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(80) :: lines(200)
INTEGER(I4B) :: n, iunit

CALL e%SetQuietMode(math%yes)

! Test 1: vector of FluidMaterial_
BLOCK
  TYPE(FluidMaterial_), ALLOCATABLE :: vec(:)
  ALLOCATE (vec(2))
  CALL vec(1)%Initiate(name="water")
  CALL vec(2)%Initiate(name="oil")
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL FluidMaterialDisplay(vec, msg="fluid", unitNo=iunit)
  CALL ReadLines(iunit, lines, n)
  CALL OK(FindLine(lines, n, "fluid(1): ") .GT. 0, &
          "Display_Vector: entry 1")
  CALL OK(FindLine(lines, n, "fluid(2): ") .GT. 0, &
          "Display_Vector: entry 2")
  CALL OK(FindLine(lines, n, "name: oil") .GT. 0, &
          "Display_Vector: name of entry 2")
  CALL FluidMaterialDeallocate(vec)
END BLOCK

! Test 2: vector of FluidMaterialPointer_
BLOCK
  TYPE(FluidMaterialPointer_), ALLOCATABLE :: vec(:)
  ALLOCATE (vec(2))
  ALLOCATE (vec(1)%ptr)
  CALL vec(1)%ptr%Initiate(name="water")
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL FluidMaterialDisplay(vec, msg="fluid", unitNo=iunit)
  CALL ReadLines(iunit, lines, n)
  CALL OK(FindLine(lines, n, "fluid(1) ASSOCIATED: TRUE") .GT. 0, &
          "Display_Ptr_Vector: entry 1 associated")
  CALL OK(FindLine(lines, n, "fluid(2) ASSOCIATED: FALSE") .GT. 0, &
          "Display_Ptr_Vector: entry 2 not associated")
  CALL OK(FindLine(lines, n, "name: water") .GT. 0, &
          "Display_Ptr_Vector: name of entry 1")
  CALL FluidMaterialDeallocate(vec)
END BLOCK

CONTAINS

! Reads all lines of the scratch file aunit, then closes it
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
