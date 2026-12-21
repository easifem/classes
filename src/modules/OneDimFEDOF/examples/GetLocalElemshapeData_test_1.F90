!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Shape data of the hierarchical element, orders 1 to 4
!
! SetFE prepares the element for a cell. A cell of order p has p + 1
! functions. The two vertex functions add up to 1, and their
! derivatives add up to 0.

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
  INTEGER(I4B) :: n

  msg = "order "//ToString(order)//": "
  CALL obj%Initiate(order=order, mesh=dom, baseContinuity="H1", &
                    baseInterpolation="Hierarchical")
  CALL obj%SetFE(globalElement=2, islocal=math%yes)
  fe => obj%GetFEPointer()
  CALL fe%GetQuadraturePoints(quad=quad)
  CALL fe%GetLocalElemShapeData(elemsd=elemsd, quad=quad)
  n = elemsd%nips

  CALL OK(elemsd%nns .EQ. order + 1, msg//"number of functions")
  CALL OK(ALL(ABS(SUM(elemsd%N(1:2, 1:n), DIM=1) - 1.0_DFP) .LT. tol), &
          msg//"vertex functions add up to 1")
  CALL OK(ALL(ABS(SUM(elemsd%dNdXi(1:2, 1, 1:n), DIM=1)) .LT. tol), &
          msg//"their derivatives add up to 0")
  fe => NULL()
END SUBROUTINE Check
END PROGRAM main
