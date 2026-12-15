!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export and import a CSRSparsity_
!
! ExportCSRSparsity writes the sizes, the flags, IA, JA, idiag and the
! DOF_ of rows and columns. ImportCSRSparsity reads them back.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE BaseType, ONLY: CSRSparsity_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: ExportCSRSparsity
  USE HDF5FileUtility, ONLY: ImportCSRSparsity
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "ExportCSRSparsity_test_1.h5"
  TYPE(HDF5File_) :: obj
  TYPE(CSRSparsity_) :: csr, csr2

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! Pattern of the matrix [x x; 0 x]
  csr%nrow = 2
  csr%ncol = 2
  csr%nnz = 3
  csr%isSorted = .TRUE.
  csr%isInitiated = .TRUE.
  csr%isSparsityLock = .FALSE.
  csr%IA = [1, 3, 4]
  csr%JA = [1, 2, 2]
  csr%isDiagStored = .TRUE.
  csr%idiag = [1, 3]

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL ExportCSRSparsity(obj=csr, hdf5=obj, group="/csr")
  csr%isDiagStored = .FALSE.
  CALL ExportCSRSparsity(obj=csr, hdf5=obj, group="/nodiag")
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()
  CALL ImportCSRSparsity(obj=csr2, hdf5=obj, group="/csr")

  ! Test 1: sizes and flags
  BLOCK
    CALL OK(csr2%nrow .EQ. 2 .AND. csr2%ncol .EQ. 2 .AND. &
            csr2%nnz .EQ. 3, "ImportCSRSparsity: sizes")
    CALL OK(csr2%isSorted .AND. csr2%isInitiated .AND. &
            .NOT. csr2%isSparsityLock, "ImportCSRSparsity: flags")
  END BLOCK

  ! Test 2: IA and JA
  BLOCK
    CALL OK(ALL(csr2%IA .EQ. csr%IA), "ImportCSRSparsity: IA")
    CALL OK(ALL(csr2%JA .EQ. csr%JA), "ImportCSRSparsity: JA")
  END BLOCK

  ! Test 3: position of the diagonal entries
  BLOCK
    LOGICAL :: isok
    isok = csr2%isDiagStored .AND. ALLOCATED(csr2%idiag)
    IF (isok) isok = ALL(csr2%idiag .EQ. csr%idiag)
    CALL OK(isok, "ImportCSRSparsity: idiag")
  END BLOCK

  ! Test 4: without stored diagonal, import resets the flag
  BLOCK
    CALL OK(.NOT. obj%PathExists("/nodiag/IntR1/idiag"), &
            "ExportCSRSparsity: no idiag")
    CALL ImportCSRSparsity(obj=csr2, hdf5=obj, group="/nodiag")
    CALL OK(.NOT. csr2%isDiagStored, "ImportCSRSparsity: isDiagStored")
  END BLOCK

  ! Test 5: the data layout in the file
  BLOCK
    LOGICAL :: found(5)
    found(1) = obj%PathExists("/csr/IntR0/nnz")
    found(2) = obj%PathExists("/csr/BoolR0/isSorted")
    found(3) = obj%PathExists("/csr/IntR1/IA")
    found(4) = obj%PathExists("/csr/IntR1/idiag")
    found(5) = obj%PathExists("/csr/DofR0/idof")
    CALL OK(ALL(found), "ExportCSRSparsity: layout")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
