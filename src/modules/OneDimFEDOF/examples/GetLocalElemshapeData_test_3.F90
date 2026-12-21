!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Shape data of the Lagrange element, orders 1 to 4
!
! The Lagrange functions of order p add up to 1, and they give back every
! polynomial of degree p. The nodes are equidistant on [-1, 1]: the two
! end points first, then the interior nodes from left to right.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeInterpolationOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom
INTEGER(I4B) :: order

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)

DO order = 1, 4
  CALL Check(order)
END DO

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE Check(order)
  INTEGER(I4B), INTENT(IN) :: order
  CLASS(AbstractOneDimFE_), POINTER :: fe
  TYPE(ElemShapeData_) :: elemsd
  TYPE(QuadraturePoint_) :: quad
  CHARACTER(:), ALLOCATABLE :: msg
  REAL(DFP) :: nodes(order + 1)
  INTEGER(I4B) :: n, m, ii

  msg = "order "//ToString(order)//": "
  CALL obj%Initiate(order=order, mesh=dom, baseContinuity="H1", &
                    baseInterpolation="Lagrange", &
                    ipType=TypeInterpolationOpt%equidistance)
  CALL obj%SetFE(globalElement=1, islocal=math%yes)
  fe => obj%GetFEPointer()
  CALL fe%GetQuadraturePoints(quad=quad)
  CALL fe%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  n = elemsd%nips
  m = order + 1

  nodes(1:2) = [-1.0_DFP, 1.0_DFP]
  DO ii = 1, order - 1
    nodes(ii + 2) = -1.0_DFP + 2.0_DFP * REAL(ii, DFP) / REAL(order, DFP)
  END DO

  CALL OK(elemsd%nns .EQ. m, msg//"number of functions")
  CALL OK(ALL(ABS(SUM(elemsd%N(1:m, 1:n), DIM=1) - 1.0_DFP) .LT. tol), &
          msg//"functions add up to 1")
  CALL OK(ALL(ABS(SUM(elemsd%dNdXi(1:m, 1, 1:n), DIM=1)) .LT. tol), &
          msg//"derivatives add up to 0")
  CALL OK(ALL(ABS(MATMUL(nodes**order, elemsd%N(1:m, 1:n)) &
                  - quad%points(1, 1:n)**order) .LT. tol), &
          msg//"x**p is exact")
  fe => NULL()
END SUBROUTINE Check
END PROGRAM main
