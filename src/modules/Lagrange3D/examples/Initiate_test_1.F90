!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a 3D Lagrange space
!
! obj%Initiate(x, order, varname1, varname2, varname3, elemType) of
! LagrangeSpace3D_ builds one Lagrange polynomial per point and sets
! the order of the space. x holds one point per column. The space has
! no getters, so the test reads the output of Display: the order, the
! number of basis functions and one entry N(i)= per basis function.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Hexahedron
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE LagrangeSpace3D_Class, ONLY: LagrangeSpace3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LagrangeSpace3D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: linear tetrahedron, order 1 and four basis functions
BLOCK
  REAL(DFP) :: x(3, 4)
  CHARACTER(:), ALLOCATABLE :: txt

  x = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
               0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [3, 4])
  CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                    varname3="z", elemType=Tetrahedron)
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 1_I4B, "tetrahedron: order 1")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 4_I4B, &
          "tetrahedron: four basis")
  CALL OK(INDEX(txt, "N(4)=") .GT. 0, "tetrahedron: N(4) is shown")
  CALL OK(INDEX(txt, "N(5)=") .EQ. 0, "tetrahedron: no N(5)")
  CALL obj%Deallocate()
END BLOCK

! Test 2: trilinear hexahedron, order 1 and eight basis functions
BLOCK
  REAL(DFP) :: x(3, 8)
  CHARACTER(:), ALLOCATABLE :: txt

  x = RESHAPE([-1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
               -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, -1.0_DFP, &
               1.0_DFP, -1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, &
               1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, &
               1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP], [3, 8])
  CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                    varname3="z", elemType=Hexahedron)
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 1_I4B, "hexahedron: order 1")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 8_I4B, &
          "hexahedron: eight basis")
  CALL obj%Deallocate()
END BLOCK

CONTAINS

! Returns the output of Display as one line of text
FUNCTION DisplayText(space) RESULT(ans)
  CLASS(LagrangeSpace3D_), INTENT(IN) :: space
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
