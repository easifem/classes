!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a 2D Lagrange space with LagrangeSpace2D
!
! The function LagrangeSpace2D(x, order, varname1, varname2, elemType)
! returns a Lagrange space with one basis function per point. The test
! reads the output of Display to check the order and the number of
! basis functions.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle
USE LagrangeSpace2D_Class, ONLY: LagrangeSpace2D
USE LagrangeSpace2D_Class, ONLY: LagrangeSpace2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: quadratic triangle, order 2 and six basis functions
BLOCK
  TYPE(LagrangeSpace2D_) :: obj
  REAL(DFP) :: x(2, 6)
  CHARACTER(:), ALLOCATABLE :: txt

  x = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, &
               0.5_DFP, 0.0_DFP, 0.5_DFP, 0.5_DFP, 0.0_DFP, 0.5_DFP], &
              [2, 6])
  obj = LagrangeSpace2D(x=x, order=2_I4B, varname1="x", varname2="y", &
                        elemType=Triangle)
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 2_I4B, "order is 2")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 6_I4B, "six basis")
  CALL OK(INDEX(txt, "N(6)=") .GT. 0, "N(6) is shown")
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

! Returns the output of Display as one line of text
FUNCTION DisplayText(space) RESULT(ans)
  CLASS(LagrangeSpace2D_), INTENT(IN) :: space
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
