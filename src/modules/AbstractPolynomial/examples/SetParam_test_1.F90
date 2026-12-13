!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetParam of AbstractPolynomialSpace1D_
!
! AbstractPolynomialSpace1D_ is abstract, so the program defines an
! empty child type Space1D_. The order `n` is private and has no getter,
! so the test reads it back from the output of Display.

PROGRAM main
USE AbstractPolynomialSpace1D_Class, ONLY: AbstractPolynomialSpace1D_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(AbstractPolynomialSpace1D_) :: Space1D_
END TYPE Space1D_

TYPE(Space1D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the default order is zero
BLOCK
  CALL OK(GetOrderText(obj) .EQ. "0", "default order is 0")
END BLOCK

! Test 2: SetParam sets the order
BLOCK
  CALL obj%SetParam(n=7_I4B)
  CALL OK(GetOrderText(obj) .EQ. "7", "SetParam(n=7) gives order 7")
END BLOCK

! Test 3: SetParam without n keeps the order
BLOCK
  CALL obj%SetParam()
  CALL OK(GetOrderText(obj) .EQ. "7", "SetParam() keeps order 7")
END BLOCK

! Test 4: SetParam overwrites the order
BLOCK
  CALL obj%SetParam(n=2_I4B)
  CALL OK(GetOrderText(obj) .EQ. "2", "SetParam(n=2) gives order 2")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Returns the text after "order=" in the output of space%Display
FUNCTION GetOrderText(space) RESULT(ans)
  CLASS(AbstractPolynomialSpace1D_), INTENT(IN) :: space
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(:), ALLOCATABLE :: txt
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: unitno, ios, ii

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  CALL space%Display("space", unitno=unitno)
  REWIND (unitno)
  txt = ""
  readloop: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    txt = txt//TRIM(line)//" "
  END DO readloop
  CLOSE (unitno)

  ii = INDEX(txt, "order=")
  IF (ii .EQ. 0) THEN
    ans = ""
  ELSE
    ans = TRIM(ADJUSTL(txt(ii + 6:)))
  END IF
END FUNCTION GetOrderText

END PROGRAM main
