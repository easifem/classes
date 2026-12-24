!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Initiate a rectangle LIS block matrix field from a row and a column
!   field
!
! obj%Initiate(rowObj, colObj) makes the matrix of y = A x, where
! y = rowObj and x = colObj are LIS node fields.
!
! The mesh square_3x2.h5 has two Quadrangle4 elements and six nodes.
! The LIS scalar fields u1 and u2 are imported from
! Initiate_test_2.toml.
!
! - u1 (rows): broken space of order 1, so u1 has 8 DOFs.
! - u2 (columns): continuous space of order 1, so u2 has 6 DOFs.
!
! So obj is an 8 x 6 matrix with nnz = 2 * 4 * 4 = 32. It has its own
! LIS matrix with 8 rows. The CSR column indices go up to 6.
!
! With every entry of A equal to 1 and x = 1, each row of A has 4
! entries, so y = A x = 4. A second Initiate frees the old LIS matrix.
! DEALLOCATE frees the LIS matrix, but keeps the LIS vector of u2.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BlockMatrixFieldLis_Class, ONLY: BlockMatrixFieldLis_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE lis, ONLY: LIS_FALSE
USE lis, ONLY: lis_matrix_is_null
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "Initiate_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LisOmpEngine_) :: lisEngine
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: u1fedof, u2fedof, u1geofedof, u2geofedof
TYPE(ScalarFieldLis_) :: u1, u2
TYPE(BlockMatrixFieldLis_) :: obj

CALL e%SetQuietMode(math%yes)
CALL lisEngine%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u1%ImportFromToml(fedof=u1fedof, geofedof=u1geofedof, dom=dom, &
                       filename=tomlFileName, tomlName="u1")
CALL u2%ImportFromToml(fedof=u2fedof, geofedof=u2geofedof, dom=dom, &
                       filename=tomlFileName, tomlName="u2")

! Test 1: initiate from the row field u1 and the column field u2
BLOCK
  CALL obj%Initiate(rowObj=u1, colObj=u2)
  CALL OK(obj%IsInitiated(), "Initiate2: IsInitiated")
  CALL OK(obj%GetName() .EQ. "u2", "Initiate2: name of colObj")
  CALL OK(ALL(obj%SHAPE() .EQ. [8, 6]), "Initiate2: shape = [8, 6]")
  CALL OK(obj%mat%csr%nnz .EQ. 32, "Initiate2: nnz = 32")
  CALL OK(obj%isRectangle, "Initiate2: isRectangle")
  CALL OK(ASSOCIATED(obj%rowFedof, u1fedof), "Initiate2: rowFedof")
  CALL OK(ASSOCIATED(obj%colFedof, u2fedof), "Initiate2: colFedof")
END BLOCK

! Test 2: the LIS matrix has 8 rows and its own pointer
BLOCK
  CALL OK(lis_matrix_is_null(obj%lis_ptr) .EQ. LIS_FALSE, &
          "LIS: matrix is created")
  CALL OK(obj%local_n .EQ. 8, "LIS: local_n = 8")
  CALL OK(obj%global_n .EQ. 8, "LIS: global_n = 8")
  CALL OK(ALL(obj%lis_ia .EQ. obj%mat%csr%IA - 1), "LIS: lis_ia = IA - 1")
  CALL OK(ALL(obj%lis_ja .EQ. obj%mat%csr%JA - 1), "LIS: lis_ja = JA - 1")
  CALL OK(MAXVAL(obj%lis_ja) .EQ. 5, "LIS: largest column index = 5")
END BLOCK

! Test 3: y = A x with the LIS matrix
BLOCK
  REAL(DFP) :: found(8)
  INTEGER(I4B) :: tsize

  CALL obj%Set(VALUE=1.0_DFP)
  CALL u2%Set(VALUE=1.0_DFP)
  CALL obj%Matvec(x=u2, y=u1)
  CALL u1%Get(VALUE=found, tsize=tsize)
  CALL OK(tsize .EQ. 8, "Matvec: size of y = 8")
  CALL OK(ALL(ABS(found - 4.0_DFP) .LT. tol), "Matvec: y = A x = 4")
END BLOCK

! Test 4: initiate again
BLOCK
  REAL(DFP) :: found(8)
  INTEGER(I4B) :: tsize

  CALL obj%Initiate(rowObj=u1, colObj=u2)
  CALL obj%Set(VALUE=2.0_DFP)
  CALL obj%Matvec(x=u2, y=u1)
  CALL u1%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found - 8.0_DFP) .LT. tol), "Initiate again: y = 8")
END BLOCK

! Test 5: DEALLOCATE keeps the LIS vector of u2
BLOCK
  REAL(DFP) :: found(6)
  INTEGER(I4B) :: tsize

  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "DEALLOCATE: IsInitiated is false")
  CALL OK(.NOT. ALLOCATED(obj%lis_ia), "DEALLOCATE: lis_ia")
  CALL u2%Get(VALUE=found, tsize=tsize)
  CALL OK(ALL(ABS(found - 1.0_DFP) .LT. tol), "DEALLOCATE: u2 is kept")
END BLOCK

CALL u1%DEALLOCATE()
CALL u2%DEALLOCATE()
CALL u1geofedof%DEALLOCATE()
CALL u2geofedof%DEALLOCATE()
CALL u1fedof%DEALLOCATE()
CALL u2fedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lisEngine%DEALLOCATE()
END PROGRAM main
