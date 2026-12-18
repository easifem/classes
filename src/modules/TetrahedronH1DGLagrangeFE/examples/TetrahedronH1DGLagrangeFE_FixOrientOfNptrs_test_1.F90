!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: FixOrientOfNptrs and SetOrientation of TetrahedronH1DGLagrangeFE_
!
! A cubic tetrahedron has 20 nodes. Edges 1 and 5 get the orientation -1.
! Test 1: the pointer constructor allocates the element, and Initiate
! gives the cubic DOF count.
! Test 2: the DG element ignores the orientation and keeps the
! connectivity.
! Test 3: the continuous element TetrahedronH1LagrangeFE_ with the same
! orientation reverses the edge nodes. This shows that Test 2 can detect
! a change.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TetrahedronH1DGLagrangeFE_Class, ONLY: TetrahedronH1DGLagrangeFEPointer
USE TetrahedronH1DGLagrangeFE_Class, ONLY: TetrahedronH1DGLagrangeFE_
USE TetrahedronH1LagrangeFE_Class, ONLY: TetrahedronH1LagrangeFE_
IMPLICIT NONE

TYPE(TetrahedronH1DGLagrangeFE_), POINTER :: dgFE
TYPE(TetrahedronH1LagrangeFE_) :: cgFE
INTEGER(I4B) :: nptrs(20), orient(3, 4), edgeOrient(6), ii

CALL e%SetQuietMode(math%yes)

orient = 0_I4B
orient(2, :) = 1_I4B
edgeOrient = [-1_I4B, 1_I4B, 1_I4B, 1_I4B, -1_I4B, 1_I4B]

! Test 1: pointer constructor and cubic DOF count
BLOCK
  dgFE => TetrahedronH1DGLagrangeFEPointer()
  CALL OK(ASSOCIATED(dgFE), "TetrahedronH1DGLagrangeFEPointer allocates")
  CALL dgFE%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                     baseContinuity="H1", baseInterpolation="Lagrange", &
                     order=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL OK(dgFE%opt%GetTotalDOF() .EQ. 20_I4B, "cubic DOF count")
END BLOCK

! Test 2: the DG element keeps the connectivity
BLOCK
  CALL dgFE%SetOrientation(cellOrient=[1_I4B, 1_I4B, 1_I4B], &
                           faceOrient=orient, edgeOrient=edgeOrient, &
                           tCell=3_I4B, tFace=4_I4B, tEdge=6_I4B)
  nptrs = [(ii, ii=1, 20)]
  CALL dgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=20_I4B)
  CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 20)]), "DG: connectivity unchanged")
END BLOCK

! Test 3: the continuous element reverses the edge nodes
BLOCK
  CALL cgFE%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                     baseContinuity="H1", baseInterpolation="Lagrange", &
                     order=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL cgFE%SetOrientation(cellOrient=[1_I4B, 1_I4B, 1_I4B], &
                           faceOrient=orient, edgeOrient=edgeOrient, &
                           tCell=3_I4B, tFace=4_I4B, tEdge=6_I4B)
  nptrs = [(ii, ii=1, 20)]
  CALL cgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=20_I4B)
  CALL OK(ALL(nptrs(5:6) .EQ. [6_I4B, 5_I4B]), "CG: edge 1 reversed")
  CALL OK(ALL(nptrs(13:14) .EQ. [14_I4B, 13_I4B]), "CG: edge 5 reversed")
END BLOCK

CALL dgFE%DEALLOCATE()
DEALLOCATE (dgFE)
CALL cgFE%DEALLOCATE()
END PROGRAM main
