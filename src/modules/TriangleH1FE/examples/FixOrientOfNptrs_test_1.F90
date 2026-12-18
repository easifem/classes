!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: FixOrientOfNptrs and SetOrientation of TriangleH1FE_ and
!   TriangleH1DGLagrangeFE_
!
! A cubic triangle has ten nodes: three vertices, two nodes inside each
! edge and one inside the cell. Face 1 gets the orientation -1.
! Test 1: the continuous element reverses the two nodes of edge 1.
! Test 2: the DG element ignores the orientation and keeps the
! connectivity. It is made with TriangleH1DGLagrangeFEPointer.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleH1DGLagrangeFE_Class, ONLY: TriangleH1DGLagrangeFE_
USE TriangleH1DGLagrangeFE_Class, ONLY: TriangleH1DGLagrangeFEPointer
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE

TYPE(TriangleH1LagrangeFE_) :: cgFE
TYPE(TriangleH1DGLagrangeFE_), POINTER :: dgFE
INTEGER(I4B) :: nptrs(10), orient(3, 3), ii

CALL e%SetQuietMode(math%yes)

orient = 1_I4B
orient(1, 1) = -1_I4B

! Test 1: continuous element reverses edge 1
BLOCK
  CALL cgFE%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                     baseContinuity="H1", baseInterpolation="Lagrange", &
                     order=3_I4B, &
                     ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL cgFE%SetOrientation(faceOrient=orient, tFace=3_I4B)
  nptrs = [(ii, ii=1, 10)]
  CALL cgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=10_I4B)
  CALL OK(ALL(nptrs(1:3) .EQ. [1_I4B, 2_I4B, 3_I4B]), &
          "CG: vertices unchanged")
  CALL OK(ALL(nptrs(4:5) .EQ. [5_I4B, 4_I4B]), "CG: edge 1 reversed")
  CALL OK(ALL(nptrs(6:10) .EQ. [(ii, ii=6, 10)]), "CG: rest unchanged")
  CALL cgFE%DEALLOCATE()
END BLOCK

! Test 2: DG element keeps the connectivity
BLOCK
  dgFE => TriangleH1DGLagrangeFEPointer()
  CALL OK(ASSOCIATED(dgFE), "TriangleH1DGLagrangeFEPointer allocates")
  CALL dgFE%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                     baseContinuity="H1", baseInterpolation="Lagrange", &
                     order=3_I4B, &
                     ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL dgFE%SetOrientation(faceOrient=orient, tFace=3_I4B)
  nptrs = [(ii, ii=1, 10)]
  CALL dgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=10_I4B)
  CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 10)]), "DG: connectivity unchanged")
  CALL dgFE%DEALLOCATE()
  DEALLOCATE (dgFE)
END BLOCK

END PROGRAM main
