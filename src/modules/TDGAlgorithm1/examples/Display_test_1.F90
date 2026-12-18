!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Display of TDGAlgorithm1_
!
! Display writes the message and isInit to a unit. If the object is
! initiated, it also writes nrow, ncol and the coefficients. The test
! writes to a scratch file and reads it back. Display only reads the
! object, so it also works on an INTENT(IN) argument (Test 3).

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE TDGAlgorithm1_Class, ONLY: TDGAlgorithm1_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: times(2) = [0.0_DFP, 1.0_DFP]
TYPE(TDGAlgorithm1_) :: obj
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: unitno

CALL e%SetQuietMode(math%yes)

! Test 1: a new object shows only the message and isInit
BLOCK
  OPEN (newunit=unitno, status="scratch", action="readwrite")
  CALL obj%Display("TDGAlgorithm1 test", unitno=unitno)
  CALL OK(FirstLine(unitno) .EQ. "TDGAlgorithm1 test", &
          "not initiated: first line is msg")
  CALL OK(HasLine(unitno, "isInit:"), "not initiated: isInit")
  CALL OK(.NOT. HasLine(unitno, "nrow:"), "not initiated: no nrow")
  CLOSE (unitno)
END BLOCK

! Test 2: an initiated object also shows nrow and the coefficients
BLOCK
  CALL GetTimeShapeData(1_I4B, elemsd, facetElemsd)
  CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd)
  OPEN (newunit=unitno, status="scratch", action="readwrite")
  CALL obj%Display("TDGAlgorithm1 test", unitno=unitno)
  CALL OK(FirstLine(unitno) .EQ. "TDGAlgorithm1 test", &
          "initiated: first line is msg")
  CALL OK(HasLine(unitno, "nrow:"), "initiated: nrow")
  CALL OK(HasLine(unitno, "mt:"), "initiated: mt")
  CALL OK(HasLine(unitno, "kt:"), "initiated: kt")
  CLOSE (unitno)
END BLOCK

! Test 3: Display of an INTENT(IN) argument
BLOCK
  OPEN (newunit=unitno, status="scratch", action="readwrite")
  CALL ShowReadOnly(obj, unitno)
  CALL OK(HasLine(unitno, "nrow:"), "INTENT(IN) object: nrow")
  CLOSE (unitno)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Displays an object that the caller may only read
SUBROUTINE ShowReadOnly(algo, iunit)
  TYPE(TDGAlgorithm1_), INTENT(IN) :: algo
  INTEGER(I4B), INTENT(IN) :: iunit

  CALL algo%Display("TDGAlgorithm1 test", unitno=iunit)
END SUBROUTINE ShowReadOnly

! Shape data of a Lagrange time element on times and of its facets
SUBROUTINE GetTimeShapeData(order, elemsd, facetElemsd)
  INTEGER(I4B), INTENT(IN) :: order
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd

  TYPE(OneDimLagrangeFE_) :: fe
  TYPE(ElemShapeData_) :: geoelemsd
  TYPE(QuadraturePoint_) :: quad

  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=order, quadratureIsOrder=.TRUE., &
                   quadratureOrder=2 * order + 2)
  CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                     geoelemsd=geoelemsd, quad=quad)
  CALL fe%GetGlobalTimeFacetElemShapeData(elemsd=facetElemsd, &
                                          times=times, geoelemsd=geoelemsd)
  CALL fe%DEALLOCATE()
END SUBROUTINE GetTimeShapeData

! First line of the file
FUNCTION FirstLine(iunit) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(256) :: ans

  REWIND (iunit)
  READ (iunit, "(A)") ans
END FUNCTION FirstLine

! True if a line of the file starts with key
FUNCTION HasLine(iunit, key) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: iunit
  CHARACTER(*), INTENT(IN) :: key
  LOGICAL(LGT) :: ans

  CHARACTER(256) :: line, msg
  INTEGER(I4B) :: ios

  ans = .FALSE.
  REWIND (iunit)
  lines: DO
    READ (iunit, "(A)", iostat=ios, iomsg=msg) line
    IF (ios .NE. 0) EXIT lines
    IF (INDEX(ADJUSTL(line), key) .EQ. 1) THEN
      ans = .TRUE.
      EXIT lines
    END IF
  END DO lines
END FUNCTION HasLine

END PROGRAM main
