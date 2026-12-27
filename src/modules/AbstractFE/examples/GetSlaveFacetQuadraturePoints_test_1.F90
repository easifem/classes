!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Quadrature points of a master face in the slave cell
!
! Two cells share one face. The face quadrature points of the master cell
! and the points returned by GetSlaveFacetQuadraturePoints for the slave
! cell must map to the same physical points, with the same weights.
! The orientation codes follow the rules of the mesh: the sign rule for a
! line face, FaceShapeMetaData_* for a triangle or quadrangle face.
! The cases are two triangles, two quadrangles, two tetrahedra and two
! hexahedra, one of them with a rotated local numbering.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ElemshapeData_Method, ONLY: GetInterpolation_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronH1LagrangeFE_Class, ONLY: HexahedronH1LagrangeFE_
USE QuadrangleH1LagrangeFE_Class, ONLY: QuadrangleH1LagrangeFE_
USE QuadraturePoint_Method, ONLY: GetQuadratureWeights_
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE ReferenceTriangle_Method, ONLY: FaceShapeMetaData_Triangle
USE Test_Method, ONLY: OK
USE TetrahedronH1LagrangeFE_Class, ONLY: TetrahedronH1LagrangeFE_
USE TriangleH1LagrangeFE_Class, ONLY: TriangleH1LagrangeFE_
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: two triangles share the edge with global vertices 2 and 3.
! Master [1,2,3], face 2 is [2,3]. Slave [2,4,3], face 3 is [3,2].
BLOCK
  TYPE(TriangleH1LagrangeFE_) :: fe
  REAL(DFP) :: xm(2, 3), xs(2, 3)

  CALL fe%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                   baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                   quadratureIsHomogeneous=.TRUE., &
                   quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

  xm(:, 1) = [0.0_DFP, 0.0_DFP]
  xm(:, 2) = [2.0_DFP, 0.0_DFP]
  xm(:, 3) = [0.5_DFP, 1.5_DFP]
  xs(:, 1) = xm(:, 2)
  xs(:, 2) = [2.5_DFP, 2.0_DFP]
  xs(:, 3) = xm(:, 3)

  CALL Check(fe, fe, xm, xs, 2_I4B, 3_I4B, LineOrient([2, 3]), &
             LineOrient([3, 2]), "triangle")
  CALL fe%DEALLOCATE()
END BLOCK

! Test 2: two quadrangles share the edge with global vertices 2 and 5.
! Master [1,2,5,4], face 2 is [2,5]. Slave [2,3,6,5], face 4 is [5,2].
BLOCK
  TYPE(QuadrangleH1LagrangeFE_) :: fe
  REAL(DFP) :: xm(2, 4), xs(2, 4)

  CALL fe%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                   baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                   quadratureIsHomogeneous=.TRUE., &
                   quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

  xm(:, 1) = [0.0_DFP, 0.0_DFP]
  xm(:, 2) = [1.0_DFP, 0.2_DFP]
  xm(:, 3) = [1.3_DFP, 1.1_DFP]
  xm(:, 4) = [-0.2_DFP, 1.0_DFP]
  xs(:, 1) = xm(:, 2)
  xs(:, 2) = [2.2_DFP, 0.0_DFP]
  xs(:, 3) = [2.5_DFP, 1.4_DFP]
  xs(:, 4) = xm(:, 3)

  CALL Check(fe, fe, xm, xs, 2_I4B, 4_I4B, LineOrient([2, 5]), &
             LineOrient([5, 2]), "quadrangle")
  CALL fe%DEALLOCATE()
END BLOCK

! Test 3: two tetrahedra share the face with global vertices 2, 3, 4.
! Master [1,2,3,4], face 4 is [2,3,4]. Slave [3,2,5,4], face 2 is [3,2,4].
BLOCK
  TYPE(TetrahedronH1LagrangeFE_) :: fe
  REAL(DFP) :: xm(3, 4), xs(3, 4)

  CALL fe%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                   baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                   quadratureIsHomogeneous=.TRUE., &
                   quadratureIsOrder=.TRUE., quadratureOrder=[4_I4B])

  xm(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  xm(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  xm(:, 3) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  xm(:, 4) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  xs(:, 1) = xm(:, 3)
  xs(:, 2) = xm(:, 2)
  xs(:, 3) = [1.0_DFP, 1.0_DFP, 1.0_DFP]
  xs(:, 4) = xm(:, 4)

  CALL Check(fe, fe, xm, xs, 4_I4B, 2_I4B, TriOrient([2, 3, 4]), &
             TriOrient([3, 2, 4]), "tetrahedron")
  CALL fe%DEALLOCATE()
END BLOCK

! Test 4 and 5: two hexahedra share the face x = 1.
! Master is the unit cube [1,...,8], face 4 is [2,3,7,6].
BLOCK
  TYPE(HexahedronH1LagrangeFE_) :: fe
  REAL(DFP) :: xm(3, 8), xs(3, 8)

  CALL fe%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                   baseContinuity="H1", baseInterpolation="Lagrange", &
                   order=1_I4B, ipType=TypeInterpolationOpt%Equidistance, &
                   quadratureIsHomogeneous=.TRUE., &
                   quadratureIsOrder=.TRUE., quadratureOrder=[3_I4B])

  xm(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  xm(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  xm(:, 3) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
  xm(:, 4) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  xm(:, 5:8) = xm(:, 1:4)
  xm(3, 5:8) = 1.0_DFP

  ! Slave [2,9,10,3,6,11,12,7], face 3 is [2,6,7,3]
  xs(:, 1) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  xs(:, 2) = [2.0_DFP, 0.0_DFP, 0.0_DFP]
  xs(:, 3) = [2.0_DFP, 1.0_DFP, 0.0_DFP]
  xs(:, 4) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
  xs(:, 5:8) = xs(:, 1:4)
  xs(3, 5:8) = 1.0_DFP

  CALL Check(fe, fe, xm, xs, 4_I4B, 3_I4B, QuadOrient([2, 3, 7, 6]), &
             QuadOrient([2, 6, 7, 3]), "hexahedron")

  ! Slave rotated about x, [3,10,12,7,2,9,11,6], face 3 is [3,2,6,7]
  xs(:, 1) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
  xs(:, 2) = [2.0_DFP, 1.0_DFP, 0.0_DFP]
  xs(:, 3) = [2.0_DFP, 1.0_DFP, 1.0_DFP]
  xs(:, 4) = [1.0_DFP, 1.0_DFP, 1.0_DFP]
  xs(:, 5) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  xs(:, 6) = [2.0_DFP, 0.0_DFP, 0.0_DFP]
  xs(:, 7) = [2.0_DFP, 0.0_DFP, 1.0_DFP]
  xs(:, 8) = [1.0_DFP, 0.0_DFP, 1.0_DFP]

  CALL Check(fe, fe, xm, xs, 4_I4B, 3_I4B, QuadOrient([2, 3, 7, 6]), &
             QuadOrient([3, 2, 6, 7]), "rotated hexahedron")
  CALL fe%DEALLOCATE()
END BLOCK

CONTAINS

! The physical points and the weights of both cells must agree
SUBROUTINE Check(master, slave, xm, xs, lm, ls, om, os, label)
  CLASS(AbstractFE_), INTENT(INOUT) :: master, slave
  REAL(DFP), INTENT(IN) :: xm(:, :), xs(:, :)
  INTEGER(I4B), INTENT(IN) :: lm, ls, om(:), os(:)
  CHARACTER(*), INTENT(IN) :: label

  TYPE(QuadraturePoint_) :: qm, qs, facetQuad
  TYPE(ElemShapeData_) :: em, es
  REAL(DFP) :: pm(3, 100), ps(3, 100), wm(100), ws(100)
  INTEGER(I4B) :: mr, mc, sr, sc, tm, ts

  CALL master%GetFacetQuadraturePoints(quad=qm, facetQuad=facetQuad, &
                                       localFaceNumber=lm)
  CALL slave%GetSlaveFacetQuadraturePoints( &
    quad=qs, facetQuad=facetQuad, localFaceNumber=ls, &
    masterFaceOrient=om, slaveFaceOrient=os)

  CALL master%GetLocalElemShapeData(elemsd=em, quad=qm)
  CALL slave%GetLocalElemShapeData(elemsd=es, quad=qs)
  CALL GetInterpolation_(obj=em, ans=pm, val=xm, nrow=mr, ncol=mc)
  CALL GetInterpolation_(obj=es, ans=ps, val=xs, nrow=sr, ncol=sc)

  CALL OK(mc .EQ. sc, label//": same number of points")
  CALL OK(ALL(ABS(pm(1:mr, 1:mc) - ps(1:mr, 1:mc)) .LT. tol), &
          label//": same physical points")

  CALL GetQuadratureWeights_(obj=qm, weights=wm, tsize=tm)
  CALL GetQuadratureWeights_(obj=qs, weights=ws, tsize=ts)
  CALL OK(ALL(ABS(wm(1:tm) - ws(1:ts)) .LT. tol), label//": same weights")
END SUBROUTINE Check

! Orientation code of a line face, as in the mesh
FUNCTION LineOrient(face) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: face(2)
  INTEGER(I4B) :: ans(1)
  ans(1) = 1
  IF (face(1) .GT. face(2)) ans(1) = -1
END FUNCTION LineOrient

! Orientation code of a triangle face, as in the mesh
FUNCTION TriOrient(face) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: face(3)
  INTEGER(I4B) :: ans(3), sorted(3), face0(3)
  ! the routine takes face as INTENT(INOUT)
  ans = 0
  face0 = face
  CALL FaceShapeMetaData_Triangle(face=face0, sorted_face=sorted, &
                                  faceOrient=ans)
END FUNCTION TriOrient

! Orientation code of a quadrangle face, as in the mesh
FUNCTION QuadOrient(face) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: face(4)
  INTEGER(I4B) :: ans(3), sorted(4)
  CALL FaceShapeMetaData_Quadrangle(face=face, sorted_face=sorted, &
                                    faceOrient=ans)
END FUNCTION QuadOrient

END PROGRAM main
