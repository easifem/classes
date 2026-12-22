!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Mass matrix of a vector field with unit density
!
! VectorFieldAssembleMassMatrix(tanmat, nodeField, reset, scale) adds
! scale times the mass matrix with density 1 to tanmat. The mesh and the
! entries of the matrix are explained in VectorFieldAssembleMassMatrix
! test 1.

PROGRAM main
USE AssembleMassMatrixUtility, ONLY: VectorFieldAssembleMassMatrix
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MatrixField_Class, ONLY: MatrixField_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AssembleMassMatrix_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: v
TYPE(MatrixField_) :: tanmat
REAL(DFP) :: ones(12), y(12)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL v%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="v")
CALL tanmat%Initiate(obj2=v)
CALL VectorFieldAssembleMassMatrix( &
  tanmat=tanmat, nodeField=v, reset=math%yes, scale=1.0_DFP)

! Test 1: each component gets the scalar mass matrix
BLOCK
  CALL OK(ABS(GetEntry(1, 1, 1, 1) - 50.0_DFP / 9.0_DFP) .LT. tol, &
          "M(1x,1x)")
  CALL OK(ABS(GetEntry(1, 1, 2, 2) - 50.0_DFP / 9.0_DFP) .LT. tol, &
          "M(1y,1y)")
  CALL OK(ABS(GetEntry(5, 5, 2, 2) - 100.0_DFP / 9.0_DFP) &
          .LT. tol, "M(5y,5y)")
  CALL OK(ABS(GetEntry(1, 5, 1, 1) - 25.0_DFP / 9.0_DFP) .LT. tol, &
          "M(1x,5x)")
  CALL OK(ABS(GetEntry(1, 6, 2, 2) - 25.0_DFP / 18.0_DFP) &
          .LT. tol, "M(1y,6y)")
END BLOCK

! Test 2: two components are not coupled
BLOCK
  CALL OK(ABS(GetEntry(1, 1, 1, 2)) .LT. tol, "M(1x,1y) = 0")
  CALL OK(ABS(GetEntry(1, 5, 2, 1)) .LT. tol, "M(1y,5x) = 0")
END BLOCK

! Test 3: the sum of all entries is 2 * area
BLOCK
  ones = 1.0_DFP
  CALL tanmat%Matvec(x=ones, y=y)
  CALL OK(ABS(SUM(y) - 2.0_DFP * 100.0_DFP) .LT. tol, &
          "sum = 2 * area")
END BLOCK

! Test 4: reset and scale
BLOCK
  CALL VectorFieldAssembleMassMatrix( &
    tanmat=tanmat, nodeField=v, reset=math%yes, scale=2.0_DFP)
  CALL OK(ABS(GetEntry(1, 1, 1, 1) - 2.0_DFP * 50.0_DFP / 9.0_DFP) &
          .LT. tol, "reset, scale = 2")
END BLOCK

CALL tanmat%DEALLOCATE()
CALL v%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! Entry of tanmat at (node i, component idof), (node j, component jdof)
FUNCTION GetEntry(i, j, idof, jdof) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: i, j, idof, jdof
  REAL(DFP) :: ans

  CALL tanmat%Get(iNodeNum=i, jNodeNum=j, islocal=math%yes, idof=idof, &
                  jdof=jdof, VALUE=ans)
END FUNCTION GetEntry

END PROGRAM main
