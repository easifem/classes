!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 1D Lagrange space
!
! obj%Initiate(x, order, varname) of LagrangeSpace1D_ builds one
! Lagrange polynomial per point and sets the order of the space.
! Pass order = SIZE(x) - 1. The test reads the output of Display: the
! order, the number of basis functions and one line N(i)= per basis
! function. See GetBasis_test_1.F90 for the values of the basis.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LagrangeSpace1D_Class, ONLY: LagrangeSpace1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LagrangeSpace1D_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(x=[-1.0_DFP, 0.0_DFP, 1.0_DFP], order=2_I4B, &
                  varname="x")

! Test 1: order 2 and three basis functions
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 2_I4B, "order is 2")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 3_I4B, "three basis")
  CALL OK(INDEX(txt, "N(1)=") .GT. 0, "N(1) is shown")
  CALL OK(INDEX(txt, "N(3)=") .GT. 0, "N(3) is shown")
  CALL OK(INDEX(txt, "N(4)=") .EQ. 0, "no N(4)")
END BLOCK

! Test 2: two points give a space of order 1
BLOCK
  TYPE(LagrangeSpace1D_) :: lin
  CHARACTER(:), ALLOCATABLE :: txt

  CALL lin%Initiate(x=[0.0_DFP, 1.0_DFP], order=1_I4B, varname="t")
  txt = DisplayText(lin)
  CALL OK(IntAfter(txt, "order=") .EQ. 1_I4B, "linear: order is 1")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 2_I4B, &
          "linear: two basis")
  CALL lin%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()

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
