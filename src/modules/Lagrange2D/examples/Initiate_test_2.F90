!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate a 2D Lagrange space twice
!
! obj%Initiate(...) of LagrangeSpace2D_ can be called again on the same
! object, without Deallocate in between. The new basis replaces the old
! one. The space has no getters, so the test reads the output of Display.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle
USE LagrangeSpace2D_Class, ONLY: LagrangeSpace2D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LagrangeSpace2D_) :: obj
REAL(DFP) :: x1(2, 3), x2(2, 6)

CALL e%SetQuietMode(math%yes)

! order 1 triangle: three vertices
x1 = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
             [2, 3])

! order 2 triangle: three vertices, then three edge midpoints
x2 = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, &
              0.5_DFP, 0.0_DFP, 0.5_DFP, 0.5_DFP, 0.0_DFP, 0.5_DFP], &
             [2, 6])

CALL obj%Initiate(x=x1, order=1_I4B, varname1="x", varname2="y", &
                  elemType=Triangle)

! Test 1: the same arguments again give the same space
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt1, txt2

  txt1 = DisplayText(obj)
  CALL obj%Initiate(x=x1, order=1_I4B, varname1="x", varname2="y", &
                    elemType=Triangle)
  txt2 = DisplayText(obj)
  CALL OK(IntAfter(txt2, "Total Basis=") .EQ. 3_I4B, &
          "same arguments: three basis")
  CALL OK(txt1 .EQ. txt2, "same arguments: same space")
END BLOCK

! Test 2: a higher order replaces the old basis by a larger one
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%Initiate(x=x2, order=2_I4B, varname1="x", varname2="y", &
                    elemType=Triangle)
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 2_I4B, "order 2: order is 2")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 6_I4B, &
          "order 2: six basis")
END BLOCK

! Test 3: a lower order replaces the old basis by a smaller one
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%Initiate(x=x1, order=1_I4B, varname1="x", varname2="y", &
                    elemType=Triangle)
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 1_I4B, "order 1: order is 1")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 3_I4B, &
          "order 1: three basis")
  CALL OK(INDEX(txt, "N(4)=") .EQ. 0, "order 1: no N(4)")
END BLOCK

CALL obj%Deallocate()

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
