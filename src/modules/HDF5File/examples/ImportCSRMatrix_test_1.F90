!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Import a CSRMatrix_ from a file with the older layout
!
! Files written before 2026-12-15 have the data of the matrix directly
! below the group, for example group/A and group/csr/IA. They also have no
! isDiagStored. ImportCSRMatrix still reads them.

PROGRAM main
  USE BaseType, ONLY: CSRMatrix_
  USE BaseType, ONLY: DOF_
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: ExportDOF
  USE HDF5FileUtility, ONLY: ImportCSRMatrix
  USE String_Class, ONLY: String
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "ImportCSRMatrix_test_1.h5"
  REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
  TYPE(HDF5File_) :: obj
  TYPE(CSRMatrix_) :: mat
  TYPE(DOF_) :: dof

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! The matrix [2 -1; 0 3] in the older layout
  dof%storageFMT = 1
  dof%mapRow = 2
  dof%valMap = [1, 3]

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL obj%WRITE(dsetname="/mat/csrOwnership", vals=math%yes)
  CALL obj%WRITE(dsetname="/mat/tDimension", vals=2_I4B)
  CALL obj%WRITE(dsetname="/mat/matrixProp", vals=String("SYM"))
  CALL obj%WRITE(dsetname="/mat/A", vals=[2.0_DFP, -1.0_DFP, 3.0_DFP])
  CALL obj%WRITE(dsetname="/mat/csr/nnz", vals=3_I4B)
  CALL obj%WRITE(dsetname="/mat/csr/ncol", vals=2_I4B)
  CALL obj%WRITE(dsetname="/mat/csr/nrow", vals=2_I4B)
  CALL obj%WRITE(dsetname="/mat/csr/isSorted", vals=math%yes)
  CALL obj%WRITE(dsetname="/mat/csr/isInitiated", vals=math%yes)
  CALL obj%WRITE(dsetname="/mat/csr/isSparsityLock", vals=math%no)
  CALL obj%WRITE(dsetname="/mat/csr/IA", vals=[1_I4B, 3_I4B, 4_I4B])
  CALL obj%WRITE(dsetname="/mat/csr/JA", vals=[1_I4B, 2_I4B, 2_I4B])
  CALL ExportDOF(obj=dof, hdf5=obj, group="/mat/csr/idof")
  CALL ExportDOF(obj=dof, hdf5=obj, group="/mat/csr/jdof")
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()
  CALL ImportCSRMatrix(obj=mat, hdf5=obj, group="/mat")

  ! Test 1: scalars and values
  BLOCK
    CALL OK(mat%csrOwnership .AND. mat%tDimension .EQ. 2, &
            "ImportCSRMatrix: csrOwnership and tDimension")
    CALL OK(TRIM(mat%matrixProp) .EQ. "SYM", "ImportCSRMatrix: matrixProp")
    CALL OK(ALL(ABS(mat%A - [2.0_DFP, -1.0_DFP, 3.0_DFP]) .LT. tol), &
            "ImportCSRMatrix: A")
  END BLOCK

  ! Test 2: sparsity pattern
  BLOCK
    INTEGER(I4B) :: sizes(3)
    sizes = [mat%csr%nrow, mat%csr%ncol, mat%csr%nnz]
    CALL OK(ALL(sizes .EQ. [2, 2, 3]), "ImportCSRMatrix: csr sizes")
    CALL OK(mat%csr%isSorted .AND. mat%csr%isInitiated .AND. &
            .NOT. mat%csr%isSparsityLock .AND. &
            .NOT. mat%csr%isDiagStored, "ImportCSRMatrix: csr flags")
    CALL OK(ALL(mat%csr%IA .EQ. [1, 3, 4]) .AND. &
            ALL(mat%csr%JA .EQ. [1, 2, 2]), "ImportCSRMatrix: IA and JA")
  END BLOCK

  ! Test 3: DOF_ of rows and columns
  BLOCK
    CALL OK(ALL(mat%csr%idof%valMap .EQ. [1, 3]) .AND. &
            ALL(mat%csr%jdof%valMap .EQ. [1, 3]), &
            "ImportCSRMatrix: idof and jdof")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
