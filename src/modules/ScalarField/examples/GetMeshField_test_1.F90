!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Interpolate a scalar field into a mesh field
!
! The field u is order 1 Lagrange on square_3x2.h5: [0, 10] x [0, 10]
! with two Quadrangle4 elements and six nodes
! 1 (0,0), 2 (10,0), 3 (10,10), 4 (0,10), 5 (5,0), 6 (5,10).
! u holds f = 1 + 2x + 3y + 0.1xy at the nodes. Order 1 Lagrange on a
! rectangle represents this bilinear f exactly.
!
! GetMeshField(meshField, order, ipType) interpolates u at the
! interpolation points of each element and stores them in meshField.
!
! The tests check that:
!
! - order 1, equidistant: the mesh field is initiated, each element has
!   four values, equal to f at the nodes of the element; their mean
!   is f at the centroid,
! - order 2, equidistant: each element has nine values; the first four
!   are f at the vertices, and their mean is f at the centroid,
! - a constant field gives the constant at every point.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MeshField_Class, ONLY: MeshField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "Set_test_1.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
CLASS(AbstractMesh_), POINTER :: mesh
REAL(DFP) :: xij(3, 4), found(16), nodeCoord(2, 6), uval(6)
INTEGER(I4B) :: ipType(3), iel, ii, nrow, ncol, tsize, telements
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

mesh => dom%GetMeshPointer()
telements = mesh%GetTotalElements()
ipType = TypeInterpolationOpt%equidistance

nodeCoord(1, :) = [0.0_DFP, 10.0_DFP, 10.0_DFP, 0.0_DFP, 5.0_DFP, &
                   5.0_DFP]
nodeCoord(2, :) = [0.0_DFP, 0.0_DFP, 10.0_DFP, 10.0_DFP, 0.0_DFP, &
                   10.0_DFP]
DO ii = 1, 6
  uval(ii) = f(nodeCoord(:, ii))
END DO
CALL u%Set(VALUE=uval)

! Test 1: order 1, values at the nodes of each element
BLOCK
  TYPE(MeshField_) :: meshField
  CALL u%GetMeshField(meshField=meshField, order=[1, 1, 1], &
                      ipType=ipType)
  CALL OK(meshField%IsInitiated(), "order 1: IsInitiated")
  CALL OK(meshField%GetMaxNNE() .EQ. 4, "order 1: GetMaxNNE")
  CALL OK(telements .EQ. 2, "two elements")
  CALL OK(CheckElements(meshField, 4), &
          "order 1: values = f at the nodes")
  CALL meshField%DEALLOCATE()
END BLOCK

! Test 2: order 2, nine points in each element
BLOCK
  TYPE(MeshField_) :: meshField
  CALL u%GetMeshField(meshField=meshField, order=[2, 2, 2], &
                      ipType=ipType)
  CALL OK(meshField%GetMaxNNE() .EQ. 9, "order 2: GetMaxNNE")
  CALL OK(CheckElements(meshField, 9), "order 2: vertices and mean")
  CALL meshField%DEALLOCATE()
END BLOCK

! Test 3: constant field
BLOCK
  TYPE(MeshField_) :: meshField
  CALL u%Set(VALUE=4.0_DFP)
  CALL u%GetMeshField(meshField=meshField, order=[2, 2, 2], &
                      ipType=ipType)
  isok = .TRUE.
  DO iel = 1, telements
    CALL meshField%GetSpaceScalarField_(globalElement=iel, ans=found, &
                                        tsize=tsize, islocal=math%yes)
    isok = isok .AND. ALL(ABS(found(1:tsize) - 4.0_DFP) .LT. tol)
  END DO
  CALL OK(isok, "constant field")
  CALL meshField%DEALLOCATE()
END BLOCK

NULLIFY (mesh)
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

PURE FUNCTION f(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(2)
  REAL(DFP) :: ans
  ans = 1.0_DFP + 2.0_DFP * x(1) + 3.0_DFP * x(2) + 0.1_DFP * x(1) * x(2)
END FUNCTION f

! Each element has npoints values. The first four are f at the
! vertices. The mean of all values is f at the centroid.
FUNCTION CheckElements(meshField, npoints) RESULT(ans)
  TYPE(MeshField_), INTENT(IN) :: meshField
  INTEGER(I4B), INTENT(IN) :: npoints
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: jj
  REAL(DFP) :: centroid(2)

  ans = .TRUE.
  DO iel = 1, telements
    CALL mesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                           globalElement=iel, islocal=math%yes)
    CALL meshField%GetSpaceScalarField_(globalElement=iel, ans=found, &
                                        tsize=tsize, islocal=math%yes)
    ans = ans .AND. (tsize .EQ. npoints)
    DO jj = 1, 4
      ans = ans .AND. ABS(found(jj) - f(xij(1:2, jj))) .LT. tol
    END DO
    centroid = SUM(xij(1:2, 1:4), DIM=2) / 4.0_DFP
    ans = ans .AND. ABS(SUM(found(1:npoints)) / REAL(npoints, DFP) - &
                        f(centroid)) .LT. tol
  END DO
END FUNCTION CheckElements

END PROGRAM main
