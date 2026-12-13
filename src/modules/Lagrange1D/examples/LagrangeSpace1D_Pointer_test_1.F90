!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a pointer to a 1D Lagrange space
!
! LagrangeSpace1D_Pointer(x, order, varname) allocates a new
! LagrangeSpace1D_, initiates it and returns a pointer to it. The
! caller deallocates the pointer.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LagrangeSpace1D_Class, ONLY: LagrangeSpace1D_
USE LagrangeSpace1D_Class, ONLY: LagrangeSpace1D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: three points give order 2 and three basis functions
BLOCK
  CLASS(LagrangeSpace1D_), POINTER :: ptr
  CHARACTER(:), ALLOCATABLE :: txt

  ptr => LagrangeSpace1D_Pointer(x=[-1.0_DFP, 0.0_DFP, 1.0_DFP], &
                                 order=2_I4B, varname="x")
  CALL OK(ASSOCIATED(ptr), "pointer is associated")
  txt = DisplayText(ptr)
  CALL OK(IntAfter(txt, "order=") .EQ. 2_I4B, "order is 2")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 3_I4B, "three basis")
  CALL ptr%DEALLOCATE()
  DEALLOCATE (ptr)
END BLOCK

CONTAINS

! Returns the output of Display as one line of text
FUNCTION DisplayText(space) RESULT(ans)
  CLASS(LagrangeSpace1D_), INTENT(IN) :: space
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(512) :: line, iomsg
  INTEGER(I4B) :: unitno, ios

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL space%Display("space", unitno=unitno)
  REWIND (unitno)
  ans = ""
  readloop: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    ans = ans//TRIM(line)//" "
  END DO readloop
  CLOSE (unitno)
END FUNCTION DisplayText

! Returns the integer written after label in txt, or -1
FUNCTION IntAfter(txt, label) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: txt
  CHARACTER(*), INTENT(IN) :: label
  INTEGER(I4B) :: ans
  INTEGER(I4B) :: k, ios
  CHARACTER(256) :: iomsg

  ans = -1
  k = INDEX(txt, label)
  IF (k .EQ. 0) RETURN
  READ (txt(k + LEN(label):), *, IOSTAT=ios, IOMSG=iomsg) ans
  IF (ios .NE. 0) ans = -1
END FUNCTION IntAfter

END PROGRAM main
