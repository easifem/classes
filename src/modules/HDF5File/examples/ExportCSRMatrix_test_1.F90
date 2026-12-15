!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export and import a CSRMatrix_
!
! ExportCSRMatrix writes csrOwnership, tDimension, matrixProp, the values
! A and the sparsity pattern in group/CSRSparsityR0/csr. ImportCSRMatrix
! reads them back.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE BaseType, ONLY: CSRMatrix_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: ExportCSRMatrix
  USE HDF5FileUtility, ONLY: ImportCSRMatrix
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "ExportCSRMatrix_test_1.h5"
  REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
  TYPE(HDF5File_) :: obj
  TYPE(CSRMatrix_) :: mat, mat2

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! The matrix [2 -1; 0 3]
  mat%matrixProp = "SYM"
  mat%A = [2.0_DFP, -1.0_DFP, 3.0_DFP]
  mat%csr%nrow = 2
  mat%csr%ncol = 2
  mat%csr%nnz = 3
  mat%csr%isInitiated = .TRUE.
  mat%csr%IA = [1, 3, 4]
  mat%csr%JA = [1, 2, 2]

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL ExportCSRMatrix(obj=mat, hdf5=obj, group="/mat")
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()
  CALL ImportCSRMatrix(obj=mat2, hdf5=obj, group="/mat")

  ! Test 1: scalars
  BLOCK
    CALL OK(mat2%csrOwnership .AND. mat2%tDimension .EQ. 2, &
            "ImportCSRMatrix: csrOwnership and tDimension")
    CALL OK(TRIM(mat2%matrixProp) .EQ. "SYM", "ImportCSRMatrix: matrixProp")
  END BLOCK

  ! Test 2: values
  BLOCK
    CALL OK(ALL(ABS(mat2%A - mat%A) .LT. tol), "ImportCSRMatrix: A")
  END BLOCK

  ! Test 3: sparsity pattern
  BLOCK
    CALL OK(mat2%csr%nrow .EQ. 2 .AND. mat2%csr%nnz .EQ. 3, &
            "ImportCSRMatrix: csr sizes")
    CALL OK(ALL(mat2%csr%IA .EQ. mat%csr%IA) .AND. &
            ALL(mat2%csr%JA .EQ. mat%csr%JA), "ImportCSRMatrix: IA and JA")
  END BLOCK

  ! Test 4: the data layout in the file
  BLOCK
    CALL OK(obj%PathExists("/mat/BoolR0/csrOwnership") .AND. &
            obj%PathExists("/mat/IntR0/tDimension") .AND. &
            obj%PathExists("/mat/StringR0/matrixProp") .AND. &
            obj%PathExists("/mat/RealR1/A") .AND. &
            obj%PathExists("/mat/CSRSparsityR0/csr"), &
            "ExportCSRMatrix: layout")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
