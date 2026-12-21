!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Build ILUT, ILUD and ILUK factors and solve with ILUSOLVE
!
! The matrix field K is initiated from the scalar field u (6 x 6). It has
! the pattern of two Quadrangle4 elements. Its values are K(i, j) = 1,
! and K(i, i) = 10 + i, so it is not singular.
!
! Without dropped entries (large lfil, droptol = 0) the factors are
! exact: LU = K. Then ILUSOLVE gives the solution of K x = b. The test
! checks the residual with Matvec, also for the transposed matrix.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypePrecondOpt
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
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u, w
TYPE(MatrixField_) :: obj
REAL(DFP) :: rhs(6), sol(6), found(6)
INTEGER(I4B) :: ii, jj
LOGICAL(LGT) :: isok

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL w%Initiate(NAME="w", engine="NATIVE_SERIAL", fedof=fedof, &
                geofedof=geofedof)
CALL obj%Initiate(obj2=u)

! K(i, j) = 1, K(i, i) = 10 + i; not symmetric: K(1, j) = 2
DO ii = 1, 6
  DO jj = obj%mat%csr%IA(ii), obj%mat%csr%IA(ii + 1) - 1
    obj%mat%A(jj) = 1.0_DFP
    IF (ii .EQ. 1) obj%mat%A(jj) = 2.0_DFP
    IF (obj%mat%csr%JA(jj) .EQ. ii) obj%mat%A(jj) = 10.0_DFP + ii
  END DO
END DO

rhs = [1.0_DFP, -2.0_DFP, 3.0_DFP, 0.5_DFP, -1.0_DFP, 4.0_DFP]

CALL OK(.NOT. obj%IsPreconditionSet(), "IsPreconditionSet: false")

! Test 1: ILUT without dropped entries
BLOCK
  CALL obj%SetPrecondition(name=TypePrecondOpt%ilut, lfil=6, &
                           droptol=0.0_DFP)
  CALL OK(obj%IsPreconditionSet(), "ilut: IsPreconditionSet")
  CALL OK(obj%pmat%pmatName .EQ. TypePrecondOpt%ilut, "ilut: pmatName")
  CALL OK(obj%pmat%nrow .EQ. 6 .AND. obj%pmat%ncol .EQ. 6, &
          "ilut: nrow, ncol")
  isok = SIZE(obj%pmat%A) .EQ. obj%pmat%nnz .AND. &
         SIZE(obj%pmat%JA) .EQ. obj%pmat%nnz
  CALL OK(isok, "ilut: A and JA have nnz entries")
  CALL CheckExact("ilut")
END BLOCK

! Test 2: ILUD without dropped entries
BLOCK
  CALL obj%SetPrecondition(name=TypePrecondOpt%ilud, droptol=0.0_DFP)
  CALL OK(obj%pmat%pmatName .EQ. TypePrecondOpt%ilud, "ilud: pmatName")
  CALL CheckExact("ilud")
END BLOCK

! Test 3: ILUK with a large fill level
BLOCK
  CALL obj%SetPrecondition(name=TypePrecondOpt%iluk, lfil=6)
  CALL OK(ALLOCATED(obj%pmat%LEVS), "iluk: LEVS is allocated")
  CALL CheckExact("iluk")
END BLOCK

! Test 4: the default options, as in LinSolverOpt_
BLOCK
  CALL obj%SetPrecondition(name=TypePrecondOpt%ilut)
  isok = obj%pmat%lfil .EQ. 5 .AND. obj%pmat%mbloc .EQ. 10
  CALL OK(isok, "default: lfil, mbloc")
  isok = ABS(obj%pmat%droptol - 0.005_DFP) .LT. tol .AND. &
         ABS(obj%pmat%permtol - 0.1_DFP) .LT. tol .AND. &
         ABS(obj%pmat%alpha - 1.0_DFP) .LT. tol
  CALL OK(isok, "default: droptol, permtol, alpha")
  CALL OK(.NOT. ALLOCATED(obj%pmat%LEVS), &
          "default: the old LEVS is gone")
END BLOCK

! Test 5: a second call uses the new values of the matrix
BLOCK
  obj%mat%A = 2.0_DFP * obj%mat%A
  CALL obj%SetPrecondition(name=TypePrecondOpt%ilut, lfil=6, &
                           droptol=0.0_DFP)
  CALL CheckExact("second call")
END BLOCK

! Test 6: node fields, K w = u
BLOCK
  CALL u%Set(VALUE=1.0_DFP)
  CALL w%Set(VALUE=0.0_DFP)
  CALL obj%ILUSOLVE(sol=w, rhs=u)
  DO ii = 1, 6
    CALL w%Get(VALUE=sol(ii), globalNode=ii, islocal=math%yes)
  END DO
  CALL obj%Matvec(x=sol, y=found)
  CALL OK(ALL(ABS(found - 1.0_DFP) .LT. tol), "node fields: K w = u")
END BLOCK

! Test 7: Deallocate removes the preconditioner
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsPreconditionSet(), &
          "Deallocate: IsPreconditionSet is false")
END BLOCK

CALL w%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE CheckExact(msg)
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the test

  sol = 0.0_DFP
  CALL obj%ILUSOLVE(sol=sol, rhs=rhs)
  CALL obj%Matvec(x=sol, y=found)
  CALL OK(ALL(ABS(found - rhs) .LT. tol), msg//": K x = b")

  sol = 0.0_DFP
  CALL obj%ILUSOLVE(sol=sol, rhs=rhs, isTranspose=math%yes)
  CALL obj%Matvec(x=sol, y=found, isTranspose=math%yes)
  CALL OK(ALL(ABS(found - rhs) .LT. tol), msg//": K^T x = b")
END SUBROUTINE CheckExact

END PROGRAM main
