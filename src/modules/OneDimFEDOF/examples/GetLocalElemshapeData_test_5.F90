!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Global derivatives of the shape functions
!
! On a cell of length h the function x has the global derivative 1, and
! the two vertex functions have the derivatives -1/h and 1/h. The test
! uses the hierarchical element of orders 1 to 3 on the last cell of the
! domain [1, 4].

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: h = 0.75_DFP
TYPE(OneDimFEDOF_) :: obj
TYPE(OneDimDomain_), TARGET :: dom
INTEGER(I4B) :: order

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[1.0_DFP, 4.0_DFP], totalElements=4)

DO order = 1, 3
  CALL Check(order)
END DO

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE Check(order)
  INTEGER(I4B), INTENT(IN) :: order
  CLASS(AbstractOneDimFE_), POINTER :: fe
  TYPE(ElemShapeData_) :: elemsd, geoElemsd
  TYPE(QuadraturePoint_) :: quad
  CHARACTER(:), ALLOCATABLE :: msg
  REAL(DFP) :: xij(1, 2)
  INTEGER(I4B) :: n

  msg = "order "//ToString(order)//": "
  xij(1, :) = [4.0_DFP - h, 4.0_DFP]
  CALL obj%Initiate(order=order, mesh=dom, baseContinuity="H1", &
                    baseInterpolation="Hierarchical")
  CALL obj%SetFE(globalElement=4, islocal=math%yes)
  fe => obj%GetFEPointer()
  CALL fe%GetGlobalElemShapeData2(elemsd=elemsd, xij=xij, &
                                  geoelemsd=geoElemsd, quad=quad)
  n = elemsd%nips

  CALL OK(ALL(ABS(elemsd%dNdXt(1, 1, 1:n) + 1.0_DFP / h) .LT. tol), &
          msg//"derivative of the first vertex function")
  CALL OK(ALL(ABS(elemsd%dNdXt(2, 1, 1:n) - 1.0_DFP / h) .LT. tol), &
          msg//"derivative of the second vertex function")
  CALL OK(ALL(ABS(MATMUL(xij(1, 1:2), elemsd%dNdXt(1:2, 1, 1:n)) &
                  - 1.0_DFP) .LT. tol), msg//"derivative of x")
  fe => NULL()
END SUBROUTINE Check
END PROGRAM main
