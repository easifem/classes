!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: FixOrientOfNptrs and SetOrientation of TriangleH1DGLagrangeFE_
!
! A cubic triangle has 10 nodes. Face 1 (edge 1) gets the orientation -1.
! Test 1: the pointer constructor allocates the element, and Initiate
! gives the cubic DOF count.
! Test 2: the DG element ignores the orientation and keeps the
! connectivity.
! Test 3: the continuous element TriangleH1LagrangeFE_ with the same
! orientation reverses the edge nodes. This shows that Test 2 can detect
! a change.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1DGLagrangeFE_Class, ONLY: TriangleH1DGLagrangeFEPointer
USE TriangleH1DGLagrangeFE_Class, ONLY: TriangleH1DGLagrangeFE_
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE

TYPE(TriangleH1DGLagrangeFE_), POINTER :: dgFE
TYPE(TriangleH1LagrangeFE_) :: cgFE
INTEGER(I4B) :: nptrs(10), orient(3, 3), ii

CALL e%SetQuietMode(math%yes)

orient = 1_I4B
orient(1, 1) = -1_I4B

! Test 1: pointer constructor and cubic DOF count
BLOCK
  dgFE => TriangleH1DGLagrangeFEPointer()
  CALL OK(ASSOCIATED(dgFE), "TriangleH1DGLagrangeFEPointer allocates")
  CALL dgFE%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                     baseContinuity="H1", baseInterpolation="Lagrange", &
                     order=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL OK(dgFE%opt%GetTotalDOF() .EQ. 10_I4B, "cubic DOF count")
END BLOCK

! Test 2: the DG element keeps the connectivity
BLOCK
  CALL dgFE%SetOrientation(faceOrient=orient, tFace=3_I4B)
  nptrs = [(ii, ii=1, 10)]
  CALL dgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=10_I4B)
  CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 10)]), "DG: connectivity unchanged")
END BLOCK

! Test 3: the continuous element reverses the edge nodes
BLOCK
  CALL cgFE%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                     baseContinuity="H1", baseInterpolation="Lagrange", &
                     order=3_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL cgFE%SetOrientation(faceOrient=orient, tFace=3_I4B)
  nptrs = [(ii, ii=1, 10)]
  CALL cgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=10_I4B)
  CALL OK(ALL(nptrs(4:5) .EQ. [5_I4B, 4_I4B]), "CG: edge 1 reversed")
END BLOCK

CALL dgFE%DEALLOCATE()
DEALLOCATE (dgFE)
CALL cgFE%DEALLOCATE()
END PROGRAM main
