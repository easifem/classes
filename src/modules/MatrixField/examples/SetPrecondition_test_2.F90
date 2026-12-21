!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Build ILUTP and ILUDP factors, which permute the columns
!
! The matrix field K is initiated from the scalar field u (6 x 6). Its
! diagonal is small (0.01) and its other entries are large, so ILUTP and
! ILUDP swap columns. No entries are dropped, so LU = K P is exact.
!
! The test checks:
!
!- the columns are permuted, and IPERM(n+1:2n) is the inverse of
!  IPERM(1:n),
!- ILUSOLVE undoes the permutation: K x = b and K^T x = b,
!- the matrix K does not change,
!- Export and Import keep the factors.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypePrecondOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MatrixField_Class, ONLY: MatrixField_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
CHARACTER(*), PARAMETER :: filename = "./SetPrecondition_test_2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: obj, obj2
TYPE(HDF5File_) :: h5
REAL(DFP) :: rhs(6), sol(6), found(6)
REAL(DFP), ALLOCATABLE :: A0(:)
INTEGER(I4B), ALLOCATABLE :: JA0(:)
INTEGER(I4B) :: ii, jj, kk

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL obj%Initiate(obj2=u)

! small diagonal, large entries that grow with the column
DO ii = 1, 6
  DO jj = obj%mat%csr%IA(ii), obj%mat%csr%IA(ii + 1) - 1
    kk = obj%mat%csr%JA(jj)
    obj%mat%A(jj) = REAL(ii + kk * kk, DFP)
    IF (kk .EQ. ii) obj%mat%A(jj) = 0.01_DFP
  END DO
END DO
A0 = obj%mat%A
JA0 = obj%mat%csr%JA

rhs = [1.0_DFP, -2.0_DFP, 3.0_DFP, 0.5_DFP, -1.0_DFP, 4.0_DFP]

! Test 1: ILUTP
BLOCK
  CALL obj%SetPrecondition(name=TypePrecondOpt%ilutp, lfil=6, &
                           droptol=0.0_DFP, permtol=0.5_DFP, mbloc=6)
  CALL CheckPermuted("ilutp")
  CALL CheckExact(obj, "ilutp")
END BLOCK

! Test 2: ILUDP
BLOCK
  CALL obj%SetPrecondition(name=TypePrecondOpt%iludp, droptol=0.0_DFP, &
                           permtol=0.5_DFP, mbloc=6, alpha=0.0_DFP)
  CALL CheckPermuted("iludp")
  CALL CheckExact(obj, "iludp")
END BLOCK

! Test 3: Export and Import keep the factors and the permutation
BLOCK
  CALL h5%Initiate(filename=filename, mode="NEW")
  CALL h5%OPEN()
  CALL obj%Export(hdf5=h5, group="/K")
  CALL h5%DEALLOCATE()

  CALL h5%Initiate(filename=filename, mode="READ")
  CALL h5%OPEN()
  CALL obj2%Import(hdf5=h5, group="/K", rowFedof=fedof, &
                   rowGeoFedof=geofedof)
  CALL h5%DEALLOCATE()

  CALL OK(obj2%IsPreconditionSet(), "Import: IsPreconditionSet")
  CALL OK(ALL(obj2%pmat%IPERM .EQ. obj%pmat%IPERM), "Import: IPERM")
  CALL CheckExact(obj2, "Import")
  CALL obj2%DEALLOCATE()
END BLOCK

! Test 4: a copy of the matrix field has the same factors
BLOCK
  CALL obj2%Initiate(obj2=obj)
  CALL CheckExact(obj2, "copy")
  CALL obj2%DEALLOCATE()
END BLOCK

! Test 5: ILUT after ILUDP has no permutation
BLOCK
  DO ii = 1, 6
    DO jj = obj%mat%csr%IA(ii), obj%mat%csr%IA(ii + 1) - 1
      IF (obj%mat%csr%JA(jj) .EQ. ii) obj%mat%A(jj) = 500.0_DFP
    END DO
  END DO
  CALL obj%SetPrecondition(name=TypePrecondOpt%ilut, lfil=6, &
                           droptol=0.0_DFP)
  CALL OK(.NOT. ALLOCATED(obj%pmat%IPERM), "ilut: the old IPERM is gone")
  CALL CheckExact(obj, "ilut")
END BLOCK

DEALLOCATE (A0, JA0)
CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE CheckPermuted(msg)
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the test

  CALL OK(SIZE(obj%pmat%IPERM) .EQ. 12, msg//": size of IPERM")
  CALL OK(ANY(obj%pmat%IPERM(1:6) .NE. [(ii, ii=1, 6)]), &
          msg//": columns are permuted")
  CALL OK(ALL(obj%pmat%IPERM(6 + obj%pmat%IPERM(1:6)) .EQ. &
              [(ii, ii=1, 6)]), msg//": inverse permutation")
  CALL OK(ALL(ABS(obj%mat%A - A0) .LT. tol) .AND. &
          ALL(obj%mat%csr%JA .EQ. JA0), msg//": the matrix is unchanged")
END SUBROUTINE CheckPermuted

SUBROUTINE CheckExact(mat, msg)
  TYPE(MatrixField_), INTENT(INOUT) :: mat
  !! matrix field with a preconditioner
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the test

  sol = 0.0_DFP
  CALL mat%ILUSOLVE(sol=sol, rhs=rhs)
  CALL mat%Matvec(x=sol, y=found)
  CALL OK(ALL(ABS(found - rhs) .LT. tol), msg//": K x = b")

  sol = 0.0_DFP
  CALL mat%ILUSOLVE(sol=sol, rhs=rhs, isTranspose=math%yes)
  CALL mat%Matvec(x=sol, y=found, isTranspose=math%yes)
  CALL OK(ALL(ABS(found - rhs) .LT. tol), msg//": K^T x = b")
END SUBROUTINE CheckExact

END PROGRAM main
