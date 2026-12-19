!> author: Shion Shimizu
! date: 2026-12-19
! summary: Display and Deallocate of LCVStfemAlgorithm2_
!
! Display shows the content of the parent, then alpha. If the object is
! initiated, it also shows at_left, at_right, bt_left, bt_right and st.
! Display centres the label of a vector or matrix above its column, so
! the test looks for the label without the trailing blank.
!
! Deallocate frees the data of the parent and of this type, sets alpha
! to 1 and at_left, at_right to 0. Calling it twice is safe.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LCVStfemAlgorithm2_Class, ONLY: LCVStfemAlgorithm2_
USE OneDimLagrangeFE_Class, ONLY: OneDimLagrangeFE_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [0.0_DFP, 1.0_DFP]
TYPE(LCVStfemAlgorithm2_) :: obj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd

CALL e%SetQuietMode(math%yes)
CALL GetTimeShapeData(2_I4B, fe, elemsd, facetElemsd)

! Test 1: Display of an object that is not initiated
CALL OK(DisplayHas(obj, "alpha: "), "not initiated: Display shows alpha")
CALL OK(.NOT. DisplayHas(obj, "bt_right:"), &
        "not initiated: Display does not show bt_right")

! Test 2: Display of an initiated object
CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, fe=fe, &
                  alpha=0.5_DFP)
CALL OK(DisplayHas(obj, "dt: "), "initiated: Display shows dt")
CALL OK(DisplayHas(obj, "alpha: "), "initiated: Display shows alpha")
CALL OK(DisplayHas(obj, "at_right: "), "initiated: Display shows at_right")
CALL OK(DisplayHas(obj, "bt_left:"), "initiated: Display shows bt_left")
CALL OK(DisplayHas(obj, "bt_right:"), "initiated: Display shows bt_right")
CALL OK(DisplayHas(obj, " st:"), "initiated: Display shows st")

! Test 3: Deallocate resets the object
CALL obj%DEALLOCATE()
CALL OK(.NOT. obj%IsInitiated(), "Deallocate: not initiated")
CALL OK(ABS(obj%alpha - 1.0_DFP) .LT. tol, "Deallocate: alpha = 1")
CALL OK(ABS(obj%at_left) + ABS(obj%at_right) .LT. tol, &
        "Deallocate: at_left = at_right = 0")
CALL OK(ABS(obj%dt) .LT. tol, "Deallocate: dt = 0")
CALL OK(.NOT. (ALLOCATED(obj%at) .OR. ALLOCATED(obj%tat) .OR. &
               ALLOCATED(obj%bt) .OR. ALLOCATED(obj%bt_left) .OR. &
               ALLOCATED(obj%bt_right) .OR. ALLOCATED(obj%wmt) .OR. &
               ALLOCATED(obj%st)), "Deallocate: arrays of LCV freed")
CALL OK(.NOT. (ALLOCATED(obj%kt) .OR. ALLOCATED(obj%massMatCoeff)), &
        "Deallocate: arrays of the parent freed")

! Test 4: Deallocate twice is safe
CALL obj%DEALLOCATE()
CALL OK(.NOT. obj%IsInitiated(), "Deallocate twice: not initiated")

CALL fe%DEALLOCATE()

CONTAINS

! True if the output of Display has a line that contains text
FUNCTION DisplayHas(algo, text) RESULT(ans)
  CLASS(LCVStfemAlgorithm2_), INTENT(IN) :: algo
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT) :: ans

  CHARACTER(*), PARAMETER :: fname = "./Deallocate_test_1_out.txt"
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)
  INTEGER(I4B) :: ii

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL algo%Display("algorithm", unitno=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  ans = .FALSE.
  IF (.NOT. ALLOCATED(lines)) RETURN
  DO ii = 1, SIZE(lines)
    IF (INDEX(lines(ii)%chars(), text) .GT. 0) ans = .TRUE.
  END DO
END FUNCTION DisplayHas

! Lagrange time element on times, its shape data and facet shape data
SUBROUTINE GetTimeShapeData(order, fe, elemsd, facetElemsd)
  INTEGER(I4B), INTENT(IN) :: order
  TYPE(OneDimLagrangeFE_), INTENT(INOUT) :: fe
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd

  TYPE(ElemShapeData_) :: geoelemsd
  TYPE(QuadraturePoint_) :: quad

  CALL fe%DEALLOCATE()
  CALL fe%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=order, quadratureIsOrder=.TRUE., &
                   quadratureOrder=2 * order + 2)
  CALL fe%GetGlobalTimeElemShapeData(elemsd=elemsd, times=times, &
                                     geoelemsd=geoelemsd, quad=quad)
  CALL fe%GetGlobalTimeFacetElemShapeData(elemsd=facetElemsd, &
                                          times=times, geoelemsd=geoelemsd)
END SUBROUTINE GetTimeShapeData
END PROGRAM main
