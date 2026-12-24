!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Deallocate a LIS matrix field with a LIS submatrix
!
! The LIS matrix field obj is initiated from the LIS scalar field u
! (order 1 Lagrange on square_3x2.h5, six DOFs). ApplyDirichletBC with
! dbcPtrs = [1, 2] makes the LIS submatrix of the Dirichlet columns.
!
!- DEALLOCATE frees the LIS matrix and the LIS submatrix. It
!  deallocates lis_ia, lis_ja, submat_lis_ia and submat_lis_ja, and
!  resets submat_lis_ptr, submat_is and submat_ie to zero.
!- After DEALLOCATE, obj can be initiated again.
!- DEALLOCATE of a field that is not initiated does nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_matrix_is_null
USE lis, ONLY: LIS_TRUE
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE MatrixFieldLis_Class, ONLY: MatrixFieldLis_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixFieldLis_test.toml"
TYPE(LisOmpEngine_) :: lisEngine
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: u
TYPE(MatrixFieldLis_) :: obj

CALL e%SetQuietMode(math%yes)
CALL lisEngine%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

CALL obj%Initiate(obj2=u)
CALL obj%Set(VALUE=1.0_DFP)
CALL obj%ApplyDirichletBC(dbcPtrs=[1, 2])

! Test 1: the LIS submatrix exists before DEALLOCATE
BLOCK
  CALL OK(lis_matrix_is_null(obj%submat_lis_ptr) .EQ. LIS_FALSE, &
          "before: LIS submatrix exists")
  CALL OK(ALLOCATED(obj%submat_lis_ia), "before: submat_lis_ia")
END BLOCK

! Test 2: DEALLOCATE frees the LIS matrix and the LIS submatrix
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "DEALLOCATE: IsInitiated is false")
  CALL OK(.NOT. ALLOCATED(obj%lis_ia), "DEALLOCATE: lis_ia")
  CALL OK(.NOT. ALLOCATED(obj%lis_ja), "DEALLOCATE: lis_ja")
  CALL OK(.NOT. ALLOCATED(obj%submat_lis_ia), &
          "DEALLOCATE: submat_lis_ia")
  CALL OK(.NOT. ALLOCATED(obj%submat_lis_ja), &
          "DEALLOCATE: submat_lis_ja")
  CALL OK(lis_matrix_is_null(obj%submat_lis_ptr) .EQ. LIS_TRUE, &
          "DEALLOCATE: submat_lis_ptr is null")
  CALL OK(obj%submat_is .EQ. 0, "DEALLOCATE: submat_is = 0")
  CALL OK(obj%submat_ie .EQ. 0, "DEALLOCATE: submat_ie = 0")
END BLOCK

! Test 3: obj can be initiated again after DEALLOCATE
BLOCK
  CALL obj%Initiate(obj2=u)
  CALL OK(obj%IsInitiated(), "initiate again: IsInitiated")
  CALL OK(lis_matrix_is_null(obj%lis_ptr) .EQ. LIS_FALSE, &
          "initiate again: LIS matrix")
  CALL OK(lis_matrix_is_null(obj%submat_lis_ptr) .EQ. LIS_TRUE, &
          "initiate again: no LIS submatrix")
END BLOCK

! Test 4: DEALLOCATE twice does nothing the second time
BLOCK
  CALL obj%DEALLOCATE()
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "DEALLOCATE twice: IsInitiated")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lisEngine%DEALLOCATE()
END PROGRAM main
