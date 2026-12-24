!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate and deallocate a LIS block matrix field
!
! The LIS library is started by LisOmpEngine_%Initiate before any LIS
! object is made, and stopped by LisOmpEngine_%DEALLOCATE at the end.
!
! The LIS scalar field u (order 1 Lagrange on square_3x2.h5, six DOFs)
! is imported from BlockMatrixFieldLis_test.toml. The block matrix
! field obj is initiated from u. It is a 6 x 6 CSR matrix with
! nnz = 28. It also gets a LIS matrix that uses the same CSR arrays,
! with zero-based row pointers lis_ia and column indices lis_ja.
!
! DEALLOCATE frees the LIS matrix and the CSR matrix.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixFieldLis_Class, ONLY: BlockMatrixFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_matrix_is_null
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "BlockMatrixFieldLis_test.toml"
TYPE(LisOmpEngine_) :: lisEngine
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: u
TYPE(BlockMatrixFieldLis_) :: obj

CALL e%SetQuietMode(math%yes)
CALL lisEngine%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")

! Test 1: initiate from a LIS scalar field
BLOCK
  CALL obj%Initiate(obj2=u)
  CALL OK(obj%IsInitiated(), "Initiate: IsInitiated")
  CALL OK(ALL(obj%SHAPE() .EQ. [6, 6]), "Initiate: shape = [6, 6]")
  CALL OK(obj%mat%csr%nnz .EQ. 28, "Initiate: nnz = 28")
  CALL OK(obj%GetEngineName() .EQ. "LIS_OMP", "Initiate: engine")
  CALL OK(lis_matrix_is_null(obj%lis_ptr) .EQ. LIS_FALSE, &
          "Initiate: LIS matrix is created")
END BLOCK

! Test 2: the LIS arrays are the zero-based CSR arrays
BLOCK
  CALL OK(ALLOCATED(obj%lis_ia), "lis_ia: ALLOCATED")
  CALL OK(ALL(obj%lis_ia .EQ. obj%mat%csr%IA - 1), "lis_ia = IA - 1")
  CALL OK(ALL(obj%lis_ja .EQ. obj%mat%csr%JA - 1), "lis_ja = JA - 1")
END BLOCK

! Test 3: DEALLOCATE frees the LIS matrix and the CSR matrix
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "DEALLOCATE: IsInitiated is false")
  CALL OK(.NOT. ALLOCATED(obj%lis_ia), "DEALLOCATE: lis_ia")
  CALL OK(.NOT. ALLOCATED(obj%lis_ja), "DEALLOCATE: lis_ja")
  CALL OK(.NOT. ALLOCATED(obj%mat%A), "DEALLOCATE: mat%A")
END BLOCK

CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lisEngine%DEALLOCATE()
END PROGRAM main
