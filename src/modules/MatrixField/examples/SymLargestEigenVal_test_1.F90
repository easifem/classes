!> author: Vikas Sharma, Ph. D.
! date: 2026-12-04
! summary: Largest eigenvalues of a symmetric matrix field
!
! The matrix field is initiated from the scalar field u (6 x 6). All
! entries are set to zero, then the diagonal is set to [1, 2, ..., 6].
! The eigenvalues of this matrix are 1, 2, ..., 6.
!
!- SymLargestEigenVal(nev=1) returns 6.
!- SymLargestEigenVal(nev=2) returns 5 and 6.

PROGRAM main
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

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: obj
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL obj%Initiate(obj2=u)
CALL obj%Set(VALUE=0.0_DFP)
DO ii = 1, 6
  CALL obj%Set(iNodeNum=ii, jNodeNum=ii, islocal=math%yes, idof=1, &
               jdof=1, VALUE=REAL(ii, DFP))
END DO

! Test 1: the largest eigenvalue
BLOCK
  REAL(DFP) :: ans(1)

  ans = obj%SymLargestEigenVal(nev=1)
  CALL OK(ABS(ans(1) - 6.0_DFP) .LT. tol, "nev = 1: 6")
END BLOCK

! Test 2: the two largest eigenvalues
BLOCK
  REAL(DFP) :: ans(2)

  ans = obj%SymLargestEigenVal(nev=2, which="LA")
  CALL OK(ABS(MINVAL(ans) - 5.0_DFP) .LT. tol .AND. &
          ABS(MAXVAL(ans) - 6.0_DFP) .LT. tol, "nev = 2: 5 and 6")
END BLOCK

CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
