!> author: Shion Shimizu
! date: 2026-12-19
! summary: Initiate of LCVStfemAlgorithm2_ with alpha = 1
!
! With alpha = 1 the kinematic relation holds in the weak sense, as in
! VStfemAlgorithm2_. So every coefficient of LCVStfemAlgorithm2_ equals
! the one of VStfemAlgorithm2_, for each scaling option and order.
!
! The time element is a Lagrange element on [1, 1.5]. The test checks
! orders 1, 2 and 3 with the scaling options "I", "M" and "K". It also
! checks that fe is not needed for alpha = 1 and that it changes nothing
! when given.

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
USE Test_Method, ONLY: OK
USE VStfemAlgorithm2_Class, ONLY: VStfemAlgorithm2_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: times(2) = [1.0_DFP, 1.5_DFP]
CHARACTER(1), PARAMETER :: opts(3) = ["I", "M", "K"]
TYPE(LCVStfemAlgorithm2_) :: obj
TYPE(VStfemAlgorithm2_) :: vobj
TYPE(OneDimLagrangeFE_) :: fe
TYPE(ElemShapeData_) :: elemsd, facetElemsd
INTEGER(I4B) :: order, io
CHARACTER(:), ALLOCATABLE :: label

CALL e%SetQuietMode(math%yes)

DO order = 1, 3
  CALL GetTimeShapeData(order, fe, elemsd, facetElemsd)
  DO io = 1, SIZE(opts)
    label = "order "//CHAR(48 + order)//", "//opts(io)

    ! Test 1: without fe, alpha = 1 by default
    CALL obj%DEALLOCATE()
    CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                      scalingOpt=opts(io))
    CALL vobj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                       scalingOpt=opts(io))
    CALL OK(obj%IsInitiated(), label//": initiated without fe")
    CALL OK(ABS(obj%dt - 0.5_DFP) .LT. tol, label//": dt = 0.5")
    CALL Compare(label)

    ! Test 2: with fe and alpha = 1 given
    CALL obj%Initiate(elemsd=elemsd, facetElemsd=facetElemsd, &
                      scalingOpt=opts(io), fe=fe, alpha=math%one)
    CALL Compare(label//" with fe")
  END DO
END DO

CALL obj%DEALLOCATE()
CALL vobj%DEALLOCATE()
CALL fe%DEALLOCATE()

CONTAINS

! Compares the coefficients of obj and vobj
SUBROUTINE Compare(label)
  CHARACTER(*), INTENT(IN) :: label

  CALL OK(obj%nrow .EQ. vobj%nrow .AND. obj%ncol .EQ. vobj%ncol, &
          label//": nrow, ncol")
  CALL OK(Same2(obj%massMatCoeff, vobj%massMatCoeff), &
          label//": massMatCoeff")
  CALL OK(Same2(obj%dampMatCoeff, vobj%dampMatCoeff), &
          label//": dampMatCoeff")
  CALL OK(Same2(obj%stiffMatCoeff, vobj%stiffMatCoeff), &
          label//": stiffMatCoeff")
  CALL OK(Same2(obj%forceCoeff, vobj%forceCoeff), label//": forceCoeff")
  CALL OK(Same1(obj%rhs_m_u1, vobj%rhs_m_u1), label//": rhs_m_u1")
  CALL OK(Same1(obj%rhs_k_u1, vobj%rhs_k_u1), label//": rhs_k_u1")
  CALL OK(Same1(obj%rhs_c_u1, vobj%rhs_c_u1), label//": rhs_c_u1")
  CALL OK(Same1(obj%rhs_m_v1, vobj%rhs_m_v1), label//": rhs_m_v1")
  CALL OK(Same1(obj%rhs_k_v1, vobj%rhs_k_v1), label//": rhs_k_v1")
  CALL OK(Same1(obj%rhs_c_v1, vobj%rhs_c_v1), label//": rhs_c_v1")
  CALL OK(Same1(obj%initialGuess, vobj%initialGuess), &
          label//": initialGuess")
  CALL OK(Same1(obj%jumpDis, vobj%jumpDis), label//": jumpDis")
  CALL OK(Same1(obj%jumpVel, vobj%jumpVel), label//": jumpVel")
  CALL OK(Same1(obj%dis, vobj%dis), label//": dis")
  CALL OK(Same1(obj%vel, vobj%vel), label//": vel")
  CALL OK(Same1(obj%acc, vobj%acc), label//": acc")
  CALL OK(ALL(obj%jumpDis_zero .EQV. vobj%jumpDis_zero) .AND. &
          ALL(obj%dis_zero .EQV. vobj%dis_zero) .AND. &
          ALL(obj%rhs_k_u1_zero .EQV. vobj%rhs_k_u1_zero), &
          label//": zero flags")
END SUBROUTINE Compare

! True if a and b have the same shape and values within tol
FUNCTION Same1(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:), b(:)
  LOGICAL(LGT) :: ans

  ans = SIZE(a) .EQ. SIZE(b)
  IF (ans) ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION Same1

! True if a and b have the same shape and values within tol
FUNCTION Same2(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :), b(:, :)
  LOGICAL(LGT) :: ans

  ans = ALL(SHAPE(a) .EQ. SHAPE(b))
  IF (ans) ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION Same2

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
