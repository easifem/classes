!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Display of AbstractPolynomialSpace1D_
!
! AbstractPolynomialSpace1D_ is abstract, so the program defines an
! empty child type Space1D_. Display writes the message and then the
! order. The test writes to a scratch unit and reads the text back.

PROGRAM main
USE AbstractPolynomialSpace1D_Class, ONLY: AbstractPolynomialSpace1D_
USE AbstractPolynomialSpace1D_Class, ONLY: &
  AbstractPolynomialSpace1DDisplay
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE, EXTENDS(AbstractPolynomialSpace1D_) :: Space1D_
END TYPE Space1D_

TYPE(Space1D_) :: obj

CALL e%SetQuietMode(math%yes)
CALL obj%SetParam(n=3_I4B)

! Test 1: Display writes the message, then the order
BLOCK
  CHARACTER(:), ALLOCATABLE :: txt
  INTEGER(I4B) :: imsg, iorder
  txt = DisplayText(obj, use_generic=.FALSE.)
  imsg = INDEX(txt, "my space")
  iorder = INDEX(txt, "order=")
  CALL OK(imsg .GT. 0, "Display writes the message")
  CALL OK(iorder .GT. imsg, "the order comes after the message")
  CALL OK(TRIM(ADJUSTL(txt(iorder + 6:))) .EQ. "3", &
          "Display writes order 3")
END BLOCK

! Test 2: the generic AbstractPolynomialSpace1DDisplay gives the same
! text
BLOCK
  CALL OK(DisplayText(obj, use_generic=.TRUE.) .EQ. &
          DisplayText(obj, use_generic=.FALSE.), &
          "AbstractPolynomialSpace1DDisplay matches obj%Display")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Returns the output of Display as one line of text
FUNCTION DisplayText(space, use_generic) RESULT(ans)
  CLASS(AbstractPolynomialSpace1D_), INTENT(IN) :: space
  LOGICAL, INTENT(IN) :: use_generic
  CHARACTER(:), ALLOCATABLE :: ans
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: unitno, ios

  OPEN (NEWUNIT=unitno, STATUS="SCRATCH", FORM="FORMATTED", &
        ACTION="READWRITE")
  IF (use_generic) THEN
    CALL AbstractPolynomialSpace1DDisplay(space, "my space", unitno)
  ELSE
    CALL space%Display("my space", unitno=unitno)
  END IF
  REWIND (unitno)
  ans = ""
  readloop: DO
    READ (unitno, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    ans = ans//TRIM(line)//" "
  END DO readloop
  CLOSE (unitno)
  ans = TRIM(ans)
END FUNCTION DisplayText

END PROGRAM main
