!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a 1D Lagrange space
!
! obj%DEALLOCATE() of LagrangeSpace1D_ frees the basis functions and
! resets the order to 0. Afterwards Display shows order 0 and no basis
! functions, and the object can be initiated again.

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

! Test 1: after DEALLOCATE the order is 0 and there is no basis
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%DEALLOCATE()
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 0_I4B, "order is 0")
  CALL OK(INDEX(txt, "Total Basis=") .EQ. 0, "no basis is shown")
END BLOCK

! Test 2: DEALLOCATE on an empty space is safe
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%DEALLOCATE()
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 0_I4B, "second call: order 0")
END BLOCK

! Test 3: Initiate works again after DEALLOCATE
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%Initiate(x=[0.0_DFP, 1.0_DFP], order=1_I4B, varname="x")
  txt = DisplayText(obj)
  CALL OK(IntAfter(txt, "order=") .EQ. 1_I4B, "re-initiate: order 1")
  CALL OK(IntAfter(txt, "Total Basis=") .EQ. 2_I4B, &
          "re-initiate: two basis")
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
