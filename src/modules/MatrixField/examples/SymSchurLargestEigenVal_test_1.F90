!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Largest eigenvalues of a symmetric Schur complement
!
! SymSchurLargestEigenVal computes eigenvalues of S = B^T A^{-1} B, where
! A is `obj` and B is another MatrixField_. It uses the stored SuperLU
! factors of A, so A is factored first with one call to LinSolve.
!
! Both matrix fields are initiated from the scalar field u (6 x 6). All
! entries are set to zero, then the diagonals are set:
! A = diag(1, 2, 3, 4, 5, 6) and B = diag(1, 2, 3, 4, 5, 6). So
! S = diag(b(i)**2 / a(i)) = diag(1, 2, 3, 4, 5, 6).
!
!- nev = 2 with which = "LA" (default) gives 5 and 6.
!- nev = 1 with which = "LM" gives 6.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE CSRMatrix_Method, ONLY: LinSolve
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: obj, matB
INTEGER(I4B) :: ii, info
REAL(DFP) :: b(6)

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL obj%Initiate(obj2=u)
CALL matB%Initiate(obj2=u)
CALL obj%Set(VALUE=0.0_DFP)
CALL matB%Set(VALUE=0.0_DFP)
DO ii = 1, 6
  CALL obj%Set(iNodeNum=ii, jNodeNum=ii, islocal=math%yes, idof=1, &
               jdof=1, VALUE=REAL(ii, DFP))
  CALL matB%Set(iNodeNum=ii, jNodeNum=ii, islocal=math%yes, idof=1, &
                jdof=1, VALUE=REAL(ii, DFP))
END DO

! Factor A with SuperLU; the Schur products reuse the factors
b = 1.0_DFP
CALL LinSolve(A=obj%mat, B=b, isFactored=.FALSE._LGT, info=info)
CALL OK(info .EQ. 0, "LinSolve: A is factored")

! Test 1: the two algebraically largest eigenvalues
BLOCK
  REAL(DFP) :: ans(2)

  ans = obj%SymSchurLargestEigenVal(B=matB, nev=2)
  CALL OK(ABS(MINVAL(ans) - 5.0_DFP) .LT. tol .AND. &
          ABS(MAXVAL(ans) - 6.0_DFP) .LT. tol, "nev = 2: 5 and 6")
END BLOCK

! Test 2: the eigenvalue of largest magnitude
BLOCK
  REAL(DFP) :: ans(1)

  ans = obj%SymSchurLargestEigenVal(B=matB, nev=1, which="LM")
  CALL OK(ABS(ans(1) - 6.0_DFP) .LT. tol, "nev = 1, which = LM: 6")
END BLOCK

CALL matB%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
