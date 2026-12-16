!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Initiate a 3D Lagrange space that is already initiated
!
! A second call of obj%Initiate replaces the space. There is no need to
! call Deallocate in between. The space has no getters, so the test
! reads the number of basis functions from the output of Display.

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
REAL(DFP) :: xtet(3, 4), xhex(3, 8)

CALL e%SetQuietMode(math%yes)

xtet = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
               [3, 4])
xhex = RESHAPE([-1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, -1.0_DFP, &
                -1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP, -1.0_DFP, &
                1.0_DFP, -1.0_DFP, -1.0_DFP, -1.0_DFP, 1.0_DFP, &
                1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, &
                1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP], [3, 8])

CALL obj%Initiate(x=xtet, order=1_I4B, varname1="x", varname2="y", &
                  varname3="z", elemType=Tetrahedron)

! Test 1: initiate again with the same points
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%Initiate(x=xtet, order=1_I4B, varname1="x", varname2="y", &
                    varname3="z", elemType=Tetrahedron)
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 1_I4B, "same points: order 1")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 4_I4B, &
          "same points: four basis")
END BLOCK

! Test 2: initiate again with more points
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%Initiate(x=xhex, order=1_I4B, varname1="x", varname2="y", &
                    varname3="z", elemType=Hexahedron)
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 8_I4B, &
          "more points: eight basis")
END BLOCK

! Test 3: initiate again with fewer points
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%Initiate(x=xtet, order=1_I4B, varname1="x", varname2="y", &
                    varname3="z", elemType=Tetrahedron)
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 4_I4B, &
          "fewer points: four basis")
  CALL OK(INDEX(txt, "N(5)=") .EQ. 0, "fewer points: no N(5)")
END BLOCK

CALL obj%Deallocate()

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
