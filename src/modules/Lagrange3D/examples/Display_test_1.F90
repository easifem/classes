!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a 3D Lagrange space
!
! obj%Display(msg, unitno) of LagrangeSpace3D_ writes the order, the
! number of basis functions, and then one entry N(i)= per basis
! function. The test writes to a scratch unit and reads the text back.
!
! Display does not write msg at present; the test does not check it.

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

CALL e%SetQuietMode(math%yes)

! Test 1: an empty space shows only the order 0
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 0_I4B, "empty: order is 0")
  CALL OK(INDEX(txt, "Total Basis=") .EQ. 0, "empty: no basis")
END BLOCK

! Test 2: order, count and one entry per basis function, in order
BLOCK
  REAL(DFP) :: x(3, 4)
  CHARACTER(:), ALLOCATABLE :: txt
  INTEGER(I4B) :: korder, ktotal, k1, k4

  x = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
               0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
              [3, 4])
  CALL obj%Initiate(x=x, order=1_I4B, varname1="x", varname2="y", &
                    varname3="z", elemType=Tetrahedron)
  txt = DisplayText(obj)
  korder = INDEX(txt, "order=")
  ktotal = INDEX(txt, "Total Basis=")
  k1 = INDEX(txt, "N(1)=")
  k4 = INDEX(txt, "N(4)=")
  CALL OK(IntAfter(txt, "order=") .EQ. 1_I4B, "order is 1")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 4_I4B, "four basis")
  CALL OK(korder .GT. 0 .AND. korder .LT. ktotal, &
          "the order comes before the count")
  CALL OK(ktotal .LT. k1 .AND. k1 .LT. k4, "N(1) comes before N(4)")
  CALL OK(INDEX(txt, "N(5)=") .EQ. 0, "no N(5)")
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
