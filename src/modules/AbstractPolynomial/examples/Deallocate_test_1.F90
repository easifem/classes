!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate of AbstractPolynomialSpace1D_
!
! AbstractPolynomialSpace1D_ is abstract, so the program defines an
! empty child type Space1D_. The order `n` is private and has no getter,
! so the test reads it back from the output of Display.

PROGRAM main
USE AbstractPolynomialSpace1D_Class, ONLY: AbstractPolynomialSpace1D_
USE AbstractPolynomialSpace1D_Class, ONLY: &
  AbstractPolynomialSpace1DDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(AbstractPolynomialSpace1D_) :: Space1D_
END TYPE Space1D_

TYPE(Space1D_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate resets the order to zero
BLOCK
  CALL obj%SetParam(n=4_I4B)
  CALL OK(GetOrderText(obj) .EQ. "4", "order is 4 before Deallocate")
  CALL obj%DEALLOCATE()
  CALL OK(GetOrderText(obj) .EQ. "0", "Deallocate resets order to 0")
END BLOCK

! Test 2: Deallocate on an empty object is safe
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(GetOrderText(obj) .EQ. "0", "second Deallocate is safe")
END BLOCK

! Test 3: the generic AbstractPolynomialSpace1DDeallocate does the same
BLOCK
  CALL obj%SetParam(n=6_I4B)
  CALL AbstractPolynomialSpace1DDeallocate(obj)
  CALL OK(GetOrderText(obj) .EQ. "0", &
          "AbstractPolynomialSpace1DDeallocate resets order")
END BLOCK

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
