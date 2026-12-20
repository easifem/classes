!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Solve (LU) sol = rhs with the stored preconditioner
!
! This test writes the preconditioner `pmat` by hand, so the factors are
! known. SetPrecondition_test_1.F90 builds them with SetPrecondition.
!
! The matrix field is initiated from the scalar field u (6 x 6). Its
! preconditioner holds the factors L = I and an upper triangular U with
! diagonal d = [1, 2, 3, 4, 5, 6] and one off-diagonal entry
! U(1, 2) = 1.
!
! `pmat` uses the MSR format of Sparsekit, as written by ILUT:
!
!- A(1:6) holds the inverse diagonal 1 / d(i),
!- A(8) holds U(1, 2) and JA(8) its column 2,
!- JA(1:7) and JU(1:6) point to the start of each row in A and JA.
!
! With rhs = 1:
!
!- (LU) sol = rhs gives sol = [0.5, 1/2, 1/3, 1/4, 1/5, 1/6],
!- (LU)^T sol = rhs gives sol = [1, 0, 1/3, 1/4, 1/5, 1/6].
!
! ILUSOLVE works with REAL(DFP) arrays and with node fields.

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
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u, w
TYPE(MatrixField_) :: obj
REAL(DFP) :: rhs(6), sol(6), want(6), wantT(6), found(6)
INTEGER(I4B) :: ii

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL w%Initiate(NAME="w", engine="NATIVE_SERIAL", fedof=fedof, &
                geofedof=geofedof)
CALL obj%Initiate(obj2=u)

! LU factors in MSR format, see the description above
ALLOCATE (obj%pmat%A(8), obj%pmat%JA(8), obj%pmat%JU(6))
DO ii = 1, 6
  obj%pmat%A(ii) = 1.0_DFP / REAL(ii, DFP)
END DO
obj%pmat%A(7) = 0.0_DFP
obj%pmat%A(8) = 1.0_DFP
obj%pmat%JA(1) = 8
obj%pmat%JA(2:7) = 9
obj%pmat%JA(8) = 2
obj%pmat%JU(1) = 8
obj%pmat%JU(2:6) = 9
obj%pmat%isInitiated = math%yes
obj%isPmatInitiated = math%yes

rhs = 1.0_DFP
want = [0.5_DFP, (1.0_DFP / REAL(ii, DFP), ii=2, 6)]
wantT = [1.0_DFP, 0.0_DFP, (1.0_DFP / REAL(ii, DFP), ii=3, 6)]

! Test 1: (LU) sol = rhs with arrays
BLOCK
  sol = 0.0_DFP
  CALL obj%ILUSOLVE(sol=sol, rhs=rhs)
  CALL OK(ALL(ABS(sol - want) .LT. tol), "arrays: (LU) sol = rhs")
END BLOCK

! Test 2: (LU)^T sol = rhs with arrays
BLOCK
  sol = 0.0_DFP
  CALL obj%ILUSOLVE(sol=sol, rhs=rhs, isTranspose=math%yes)
  CALL OK(ALL(ABS(sol - wantT) .LT. tol), "arrays: (LU)^T sol = rhs")
END BLOCK

! Test 3: (LU) w = u with node fields
BLOCK
  CALL u%Set(VALUE=1.0_DFP)
  CALL w%Set(VALUE=0.0_DFP)
  CALL obj%ILUSOLVE(sol=w, rhs=u)
  DO ii = 1, 6
    CALL w%Get(VALUE=found(ii), globalNode=ii, islocal=math%yes)
  END DO
  CALL OK(ALL(ABS(found - want) .LT. tol), "node fields: (LU) w = u")
END BLOCK

! Test 4: (LU)^T w = u with node fields
BLOCK
  CALL w%Set(VALUE=0.0_DFP)
  CALL obj%ILUSOLVE(sol=w, rhs=u, isTranspose=math%yes)
  DO ii = 1, 6
    CALL w%Get(VALUE=found(ii), globalNode=ii, islocal=math%yes)
  END DO
  CALL OK(ALL(ABS(found - wantT) .LT. tol), &
          "node fields: (LU)^T w = u")
END BLOCK

CALL obj%DEALLOCATE()
CALL w%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
