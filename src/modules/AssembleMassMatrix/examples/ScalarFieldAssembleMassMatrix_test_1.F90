!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Mass matrix of a scalar field with unit density
!
! ScalarFieldAssembleMassMatrix(tanmat, nodeField, reset, scale) adds
! scale times the mass matrix with unit density to tanmat. If reset is
! true, tanmat is set to zero first.
!
! The mesh square_3x2.h5 has two 5 x 10 rectangles {1, 5, 6, 4} and
! {5, 2, 3, 6}, with order 1 Lagrange. For one rectangle of area A = 50:
!
!- M(i, i) = A / 9 = 50 / 9,
!- M(i, j) = A / 18 = 25 / 9 for two nodes on one edge,
!- M(i, j) = A / 36 = 25 / 18 for two opposite nodes.
!
! The row sum of node i is the integral of its shape function: 12.5 for
! the corner nodes 1, 2, 3, 4 and 25 for the shared nodes 5, 6.

PROGRAM main
USE AssembleMassMatrixUtility, ONLY: ScalarFieldAssembleMassMatrix
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AssembleMassMatrix_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: rowsum(6) = [12.5_DFP, 12.5_DFP, 12.5_DFP, &
                                     12.5_DFP, 25.0_DFP, 25.0_DFP]
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: tanmat
REAL(DFP) :: ones(6), y(6)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL tanmat%Initiate(obj2=u)
ones = 1.0_DFP

! Test 1: entries of M
BLOCK
  CALL ScalarFieldAssembleMassMatrix(tanmat=tanmat, nodeField=u, &
                                     reset=math%yes, scale=1.0_DFP)
  CALL OK(ABS(GetEntry(1, 1) - 50.0_DFP / 9.0_DFP) .LT. tol, "M(1,1)")
  CALL OK(ABS(GetEntry(5, 5) - 100.0_DFP / 9.0_DFP) .LT. tol, "M(5,5)")
  CALL OK(ABS(GetEntry(1, 5) - 25.0_DFP / 9.0_DFP) .LT. tol, "M(1,5)")
  CALL OK(ABS(GetEntry(1, 4) - 25.0_DFP / 9.0_DFP) .LT. tol, "M(1,4)")
  CALL OK(ABS(GetEntry(1, 6) - 25.0_DFP / 18.0_DFP) .LT. tol, "M(1,6)")
  CALL OK(ABS(GetEntry(1, 2)) .LT. tol, "M(1,2) = 0")
  CALL OK(ABS(GetEntry(5, 1) - GetEntry(1, 5)) .LT. tol, "symmetric")
END BLOCK

! Test 2: row sums, M * 1
BLOCK
  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ALL(ABS(y - rowsum) .LT. tol), "row sums")
  CALL OK(ABS(SUM(y) - 100.0_DFP) .LT. tol, "sum = area")
END BLOCK

! Test 3: reset and scale
BLOCK
  CALL ScalarFieldAssembleMassMatrix(tanmat=tanmat, nodeField=u, &
                                     reset=math%yes, scale=2.0_DFP)
  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ALL(ABS(y - 2.0_DFP * rowsum) .LT. tol), "reset, scale = 2")
END BLOCK

! Test 4: without reset the matrix is added
BLOCK
  CALL ScalarFieldAssembleMassMatrix(tanmat=tanmat, nodeField=u, &
                                     reset=math%no, scale=1.0_DFP)
  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ALL(ABS(y - 3.0_DFP * rowsum) .LT. tol), "no reset: added")
END BLOCK

CALL tanmat%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! Entry (i, j) of tanmat
FUNCTION GetEntry(i, j) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i, j
  REAL(DFP) :: ans

  CALL tanmat%Get(iNodeNum=i, jNodeNum=j, islocal=math%yes, idof=1, &
                  jdof=1, VALUE=ans)
END FUNCTION GetEntry

END PROGRAM main
