!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: SetOrientation of QuadrangleH1DGHierarchicalFE_
!
! A cubic hierarchical quadrangle has odd edge functions. Their sign
! depends on the edge orientation.
! Test 1: the DG element ignores the orientation -1 on face 1. Its
! shape functions stay the same as before the call.
! Test 2: the continuous element with the same orientation changes its
! shape functions. This shows that Test 1 can detect a change.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadrangleH1DGHierarchicalFE_Class, ONLY: &
  QuadrangleH1DGHierarchicalFE_
USE QuadrangleH1HierarchicalFE_Class, ONLY: QuadrangleH1HierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadrangleH1DGHierarchicalFE_) :: dgFE
TYPE(QuadrangleH1HierarchicalFE_) :: cgFE
TYPE(ElemShapeData_) :: before, after
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: orient(3, 4), faceOrder(3, 4), nns, nips
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

faceOrder = 3_I4B
orient = 1_I4B

CALL dgFE%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                   baseContinuity="H1", baseInterpolation="Hierarchical", &
                   cellOrder=[3_I4B, 3_I4B, 3_I4B], tcell=2_I4B, &
                   cellOrient=[1_I4B, 1_I4B, 1_I4B], &
                   faceOrder=faceOrder, faceOrient=orient, tface=4_I4B, &
                   ipType=TypeInterpolationOpt%Equidistance, &
                   quadratureIsHomogeneous=.TRUE., &
                   quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])

CALL cgFE%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                   baseContinuity="H1", baseInterpolation="Hierarchical", &
                   cellOrder=[3_I4B, 3_I4B, 3_I4B], tcell=2_I4B, &
                   cellOrient=[1_I4B, 1_I4B, 1_I4B], &
                   faceOrder=faceOrder, faceOrient=orient, tface=4_I4B, &
                   ipType=TypeInterpolationOpt%Equidistance, &
                   quadratureIsHomogeneous=.TRUE., &
                   quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])

CALL dgFE%GetQuadraturePoints(quad)

orient(1, 1) = -1_I4B

! Test 1: DG element keeps its shape functions
BLOCK
  CALL dgFE%GetLocalElemShapeData(elemsd=before, quad=quad)
  CALL dgFE%SetOrientation(faceOrient=orient, tFace=4_I4B)
  CALL dgFE%GetLocalElemShapeData(elemsd=after, quad=quad)
  nns = before%nns
  nips = before%nips
  CALL OK(nns .EQ. 16_I4B, "DG: cubic DOF count")
  CALL OK(MAXVAL(ABS(after%N(1:nns, 1:nips) - &
                     before%N(1:nns, 1:nips))) .LT. tol, &
          "DG: shape functions unchanged")
END BLOCK

! Test 2: continuous element changes its shape functions
BLOCK
  CALL cgFE%GetLocalElemShapeData(elemsd=before, quad=quad)
  CALL cgFE%SetOrientation(faceOrient=orient, tFace=4_I4B)
  CALL cgFE%GetLocalElemShapeData(elemsd=after, quad=quad)
  nns = before%nns
  nips = before%nips
  CALL OK(MAXVAL(ABS(after%N(1:nns, 1:nips) - &
                     before%N(1:nns, 1:nips))) .GT. 1.0E-6_DFP, &
          "CG: shape functions change")
END BLOCK

CALL dgFE%DEALLOCATE()
CALL cgFE%DEALLOCATE()

END PROGRAM main
