!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate a 1D Lagrange space more than once
!
! obj%Initiate(x, order, varname) of LagrangeSpace1D_ replaces the old
! basis. You do not need to call DEALLOCATE between two calls. The test
! reads the output of Display to check the order and the number of basis
! functions after each call.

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

CALL obj%Initiate(x=[0.0_DFP, 1.0_DFP], order=1_I4B, varname="x")

! Test 1: the second call gives a larger space
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%Initiate(x=[0.0_DFP, 0.5_DFP, 1.0_DFP], order=2_I4B, &
                    varname="x")
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 2_I4B, "larger: order is 2")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 3_I4B, &
          "larger: three basis")
  CALL OK(INDEX(txt, "N(3)=") .GT. 0, "larger: N(3) is shown")
END BLOCK

! Test 2: the third call gives a smaller space
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%Initiate(x=[0.0_DFP, 1.0_DFP], order=1_I4B, varname="x")
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 1_I4B, "smaller: order is 1")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 2_I4B, &
          "smaller: two basis")
  CALL OK(INDEX(txt, "N(3)=") .EQ. 0, "smaller: no N(3)")
END BLOCK

! Test 3: the result equals a space made by one call
BLOCK
  TYPE(LagrangeSpace1D_) :: ref

  CALL obj%Initiate(x=[-1.0_DFP, 1.0_DFP], order=1_I4B, varname="t")
  CALL ref%Initiate(x=[-1.0_DFP, 1.0_DFP], order=1_I4B, varname="t")
  CALL OK(DisplayText(obj) .EQ. DisplayText(ref), &
          "same output as a new space")
  CALL ref%DEALLOCATE()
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
