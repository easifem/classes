!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: The quadrature rule of a Lagrange cell is exact to order 2p
!
! The rule of a cell of order p integrates x**k on [-1, 1] exactly for
! k = 0, ..., 2p. The integral is 2 / (k + 1) for even k, and 0 for odd
! k. So the mass matrix of the cell is exact.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeInterpolationOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom
INTEGER(I4B) :: order

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)

DO order = 1, 4
  BLOCK
    CLASS(AbstractOneDimFE_), POINTER :: fe
    TYPE(QuadraturePoint_) :: quad
    REAL(DFP) :: want, found
    INTEGER(I4B) :: k
    LOGICAL(LGT) :: isok

    CALL obj%Initiate(order=order, mesh=dom, baseContinuity="H1", &
                      baseInterpolation="Lagrange", &
                      ipType=TypeInterpolationOpt%equidistance)
    CALL obj%SetFE(globalElement=2, islocal=math%yes)
    fe => obj%GetFEPointer()
    CALL fe%GetQuadraturePoints(quad=quad)

    isok = math%yes
    DO k = 0, 2 * order
      want = 0.0_DFP
      IF (MOD(k, 2) .EQ. 0) want = 2.0_DFP / REAL(k + 1, DFP)
      found = SUM(quad%points(2, :) * quad%points(1, :)**k)
      isok = isok .AND. (ABS(found - want) .LT. tol)
    END DO
    CALL OK(isok, "order "//ToString(order)//": exact to degree 2p")
    fe => NULL()
  END BLOCK
END DO

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
