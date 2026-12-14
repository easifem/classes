!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a 3D Lagrange space
!
! obj%Deallocate() of LagrangeSpace3D_ frees the basis functions and
! resets the order to 0. Afterwards Display shows order 0 and no basis
! functions, and the object can be initiated again.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Tetrahedron
USE LagrangeSpace3D_Class, ONLY: LagrangeSpace3D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LagrangeSpace3D_) :: obj
REAL(DFP) :: x(3, 4)

CALL e%SetQuietMode(math%yes)

x = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
             0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
            [3, 4])
CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                  varname3="z", elemType=Tetrahedron)

! Test 1: after Deallocate the order is 0 and there is no basis
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%Deallocate()
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 0_I4B, "order is 0")
  CALL OK(INDEX(txt, "Total Basis=") .EQ. 0, "no basis is shown")
END BLOCK

! Test 2: Deallocate on an empty space is safe
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%Deallocate()
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 0_I4B, "second call: order 0")
END BLOCK

! Test 3: Initiate works again after Deallocate
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                    varname3="z", elemType=Tetrahedron)
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 1_I4B, "re-initiate: order 1")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 4_I4B, &
          "re-initiate: four basis")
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
