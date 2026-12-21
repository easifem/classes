!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: The three Initiate routines give the same finite element
!
! The order is a number, an array and a table of element numbers and
! orders. With the same arguments, the element must have the same
! quadrature points and the same functions. The quadrature is
! Gauss-Lobatto, which is not the default.

PROGRAM main
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeQuadratureOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE OneDimFEDOF_Class, ONLY: OneDimFEDOF_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
INTEGER(I4B), PARAMETER :: table(2, 2) = RESHAPE([2, 3, 1, 3], [2, 2])
TYPE(OneDimFEDOF_) :: obj1, obj2, obj3
TYPE(OneDimDomain_), TARGET :: dom

CALL e%SetQuietMode(math%yes)
CALL dom%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=2)

CALL obj1%Initiate(order=3_I4B, mesh=dom, baseContinuity="H1", &
                   baseInterpolation="Hierarchical", &
                   quadratureType=TypeQuadratureOpt%gaussLobatto)
CALL obj2%Initiate(order=[3, 3], mesh=dom, baseContinuity="H1", &
                   baseInterpolation="Hierarchical", &
                   quadratureType=TypeQuadratureOpt%gaussLobatto)
CALL obj3%Initiate(order=table, mesh=dom, baseContinuity="H1", &
                   baseInterpolation="Hierarchical", &
                   quadratureType=TypeQuadratureOpt%gaussLobatto, &
                   quadratureNips=4_I4B)

CALL Compare(obj1, obj2, "number and array: ")
CALL Compare(obj1, obj3, "number and table: ")

CALL obj1%DEALLOCATE()
CALL obj2%DEALLOCATE()
CALL obj3%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE Compare(a, b, msg)
  TYPE(OneDimFEDOF_), INTENT(INOUT) :: a, b
  CHARACTER(*), INTENT(IN) :: msg
  CLASS(AbstractOneDimFE_), POINTER :: fe
  TYPE(ElemShapeData_) :: sa, sb
  TYPE(QuadraturePoint_) :: qa, qb

  CALL a%SetFE(globalElement=1, islocal=math%yes)
  fe => a%GetFEPointer()
  CALL fe%GetQuadraturePoints(quad=qa)
  CALL fe%GetLocalElemShapeData(elemsd=sa, quad=qa)
  CALL b%SetFE(globalElement=1, islocal=math%yes)
  fe => b%GetFEPointer()
  CALL fe%GetQuadraturePoints(quad=qb)
  CALL fe%GetLocalElemShapeData(elemsd=sb, quad=qb)
  fe => NULL()

  CALL OK(a%GetTotalDOF() .EQ. b%GetTotalDOF(), msg//"total DOF")
  CALL OK(ALL(SHAPE(qa%points) .EQ. SHAPE(qb%points)), msg//"points")
  IF (ANY(SHAPE(qa%points) .NE. SHAPE(qb%points))) RETURN
  ! The first Gauss-Lobatto point is the end of the reference line
  CALL OK(ABS(MINVAL(qb%points(1, :)) + 1.0_DFP) .LT. tol, &
          msg//"Gauss-Lobatto rule")
  CALL OK(ALL(ABS(qa%points - qb%points) .LT. tol), msg//"quadrature")
  CALL OK(ALL(ABS(sa%N - sb%N) .LT. tol), msg//"functions")
END SUBROUTINE Compare
END PROGRAM main
