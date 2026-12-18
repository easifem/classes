!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: FixOrientOfNptrs and SetOrientation of QuadrangleH1FE_ and
!   QuadrangleH1DGLagrangeFE_
!
! A cubic quadrangle has two nodes inside each edge. Face 1 gets the
! orientation -1.
! Test 1: the continuous element reverses the two nodes of edge 1.
! Test 2: the DG element ignores the orientation and keeps the
! connectivity. It is made with QuadrangleH1DGLagrangeFEPointer.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE QuadrangleH1DGLagrangeFE_Class, ONLY: QuadrangleH1DGLagrangeFE_
USE QuadrangleH1DGLagrangeFE_Class, ONLY: QuadrangleH1DGLagrangeFEPointer
USE QuadrangleH1LagrangeFE_Class, ONLY: QuadrangleH1LagrangeFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(QuadrangleH1LagrangeFE_) :: cgFE
TYPE(QuadrangleH1DGLagrangeFE_), POINTER :: dgFE
INTEGER(I4B) :: nptrs(16), orient(3, 4), ii

CALL e%SetQuietMode(math%yes)

orient = 1_I4B
orient(1, 1) = -1_I4B

! Test 1: continuous element reverses edge 1
BLOCK
  CALL cgFE%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                     baseContinuity="H1", baseInterpolation="Lagrange", &
                     order=3_I4B, &
                     ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL cgFE%SetOrientation(faceOrient=orient, tFace=4_I4B)
  nptrs = [(ii, ii=1, 16)]
  CALL cgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=16_I4B)
  CALL OK(ALL(nptrs(5:6) .EQ. [6_I4B, 5_I4B]), "CG: edge 1 reversed")
  CALL OK(ALL(nptrs(7:16) .EQ. [(ii, ii=7, 16)]), "CG: rest unchanged")
  CALL cgFE%DEALLOCATE()
END BLOCK

! Test 2: DG element keeps the connectivity
BLOCK
  dgFE => QuadrangleH1DGLagrangeFEPointer()
  CALL OK(ASSOCIATED(dgFE), "QuadrangleH1DGLagrangeFEPointer allocates")
  CALL dgFE%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                     baseContinuity="H1", baseInterpolation="Lagrange", &
                     order=3_I4B, &
                     ipType=TypeInterpolationOpt%Equidistance, &
                     quadratureIsHomogeneous=.TRUE., &
                     quadratureIsOrder=.TRUE., quadratureOrder=[6_I4B])
  CALL dgFE%SetOrientation(faceOrient=orient, tFace=4_I4B)
  nptrs = [(ii, ii=1, 16)]
  CALL dgFE%FixOrientOfNptrs(nptrs=nptrs, tsize=16_I4B)
  CALL OK(ALL(nptrs .EQ. [(ii, ii=1, 16)]), "DG: connectivity unchanged")
  CALL dgFE%DEALLOCATE()
  DEALLOCATE (dgFE)
END BLOCK

END PROGRAM main
