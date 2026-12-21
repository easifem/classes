!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Get the factors L and U, and undo the column permutation
!
! The matrix field K is initiated from the scalar field u (6 x 6). Its
! diagonal is small (0.01) and its other entries are large, so ILUTP
! swaps columns. No entries are dropped, so LU = K P is exact.
!
!- GetPrecondition gives L + U in a matrix field. The test multiplies
!  the dense factors and compares LU with the permuted columns of K.
!- The test solves (LU) y = b with the dense factors. Then
!  ReversePermutation gives x = P y, which solves K x = b.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypePrecondOpt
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
TYPE(ScalarField_) :: u, w
TYPE(MatrixField_) :: obj, lu
REAL(DFP) :: K(6, 6), L(6, 6), dU(6, 6), y(6), sol(6), found(6)
INTEGER(I4B) :: ii, jj, kk

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL w%Initiate(NAME="w", engine="NATIVE_SERIAL", fedof=fedof, &
                geofedof=geofedof)
CALL obj%Initiate(obj2=u)

! small diagonal, large entries that grow with the column
DO ii = 1, 6
  DO jj = obj%mat%csr%IA(ii), obj%mat%csr%IA(ii + 1) - 1
    kk = obj%mat%csr%JA(jj)
    obj%mat%A(jj) = REAL(ii + kk * kk, DFP)
    IF (kk .EQ. ii) obj%mat%A(jj) = 0.01_DFP
  END DO
END DO
CALL GetDense(obj, K)

! Test 1: ILUTP, LU = K P
BLOCK
  CALL obj%SetPrecondition(name=TypePrecondOpt%ilutp, lfil=6, &
                           droptol=0.0_DFP, permtol=0.5_DFP, mbloc=6)
  CALL obj%GetPrecondition(lu)
  CALL OK(lu%IsInitiated(), "ilutp: L + U is initiated")
  CALL OK(.NOT. lu%IsPreconditionSet(), &
          "ilutp: L + U has no preconditioner")
  CALL OK(ALL(lu%SHAPE() .EQ. [6, 6]), "ilutp: SHAPE")
  CALL SplitFactors()
  CALL OK(ALL(ABS(MATMUL(L, dU) - K(:, obj%pmat%IPERM(1:6))) .LT. tol), &
          "ilutp: LU = K P")
END BLOCK

! Test 2: ReversePermutation, y solves (LU) y = 1 and x = P y
BLOCK
  y = 1.0_DFP
  DO ii = 1, 6
    y(ii) = y(ii) - DOT_PRODUCT(L(ii, 1:ii - 1), y(1:ii - 1))
  END DO
  DO ii = 6, 1, -1
    y(ii) = (y(ii) - DOT_PRODUCT(dU(ii, ii + 1:6), y(ii + 1:6))) &
            / dU(ii, ii)
  END DO
  DO ii = 1, 6
    CALL u%Set(VALUE=y(ii), globalNode=ii, islocal=math%yes)
  END DO
  CALL obj%ReversePermutation(rhs=u, sol=w)
  DO ii = 1, 6
    CALL w%Get(VALUE=sol(ii), globalNode=ii, islocal=math%yes)
  END DO
  CALL OK(ALL(ABS(MATMUL(K, sol) - 1.0_DFP) .LT. tol), &
          "ilutp: K (P y) = b")
END BLOCK

! Test 3: ILUT, LU = K, and ReversePermutation copies the field
BLOCK
  DO ii = 1, 6
    DO jj = obj%mat%csr%IA(ii), obj%mat%csr%IA(ii + 1) - 1
      IF (obj%mat%csr%JA(jj) .EQ. ii) obj%mat%A(jj) = 500.0_DFP
    END DO
  END DO
  CALL GetDense(obj, K)
  CALL obj%SetPrecondition(name=TypePrecondOpt%ilut, lfil=6, &
                           droptol=0.0_DFP)
  CALL obj%GetPrecondition(lu)
  CALL SplitFactors()
  CALL OK(ALL(ABS(MATMUL(L, dU) - K) .LT. tol), "ilut: LU = K")

  CALL w%Set(VALUE=0.0_DFP)
  CALL obj%ReversePermutation(rhs=u, sol=w)
  DO ii = 1, 6
    CALL w%Get(VALUE=found(ii), globalNode=ii, islocal=math%yes)
  END DO
  CALL OK(ALL(ABS(found - y) .LT. tol), "ilut: the field is copied")
END BLOCK

CALL lu%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL w%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE GetDense(mat, ans)
  TYPE(MatrixField_), INTENT(IN) :: mat
  !! matrix field, 6 x 6
  REAL(DFP), INTENT(OUT) :: ans(6, 6)
  !! dense matrix

  ans = 0.0_DFP
  DO ii = 1, 6
    DO jj = mat%mat%csr%IA(ii), mat%mat%csr%IA(ii + 1) - 1
      ans(ii, mat%mat%csr%JA(jj)) = mat%mat%A(jj)
    END DO
  END DO
END SUBROUTINE GetDense

SUBROUTINE SplitFactors()
  REAL(DFP) :: both(6, 6)

  CALL GetDense(lu, both)
  L = 0.0_DFP
  dU = 0.0_DFP
  DO ii = 1, 6
    L(ii, 1:ii - 1) = both(ii, 1:ii - 1)
    L(ii, ii) = 1.0_DFP
    dU(ii, ii:6) = both(ii, ii:6)
  END DO
END SUBROUTINE SplitFactors

END PROGRAM main
