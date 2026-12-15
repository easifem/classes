!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: ReadSlab_ and ReadSlab return size 0 when nothing is read
!
! Nothing is read if the dataset does not exist or the slab is out of
! bounds. ReadSlab_ then returns tsize = 0 or nrow = ncol = 0, and does
! not change the buffer. ReadSlab returns an array of size 0. DEBUG mode
! also raises an error, so the test does not stop on errors.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: INT8
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "ReadSlab__test_2.h5"
  TYPE(HDF5File_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL obj%Append("/u", [0.1_DFP, 0.2_DFP, 0.3_DFP])
  CALL obj%Append("/m", RESHAPE([1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP], &
                                [2, 2]))
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()
  CALL e%SetStopOnError(math%no)

  ! Test 1: ReadSlab_ from a missing dataset
  BLOCK
    REAL(DFP) :: r1(5), r2(5, 5)
    INTEGER(I4B) :: n1(5), n2(5, 5), tsize, nrow, ncol
    INTEGER(INT8) :: u1(5)

    r1 = -1.0_DFP
    CALL obj%ReadSlab_("/missing", 0, 4, r1, tsize)
    CALL OK(tsize .EQ. 0, "missing, real rank-1: tsize")
    CALL OK(ALL(r1 .EQ. -1.0_DFP), "missing, real rank-1: buffer")

    CALL obj%ReadSlab_("/missing", 0, 4, r2, nrow, ncol)
    CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "missing, real rank-2")

    CALL obj%ReadSlab_("/missing", 0, 4, n1, tsize)
    CALL OK(tsize .EQ. 0, "missing, integer rank-1")

    CALL obj%ReadSlab_("/missing", 0, 4, n2, nrow, ncol)
    CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "missing, integer rank-2")

    CALL obj%ReadSlab_("/missing", 0, 4, u1, tsize)
    CALL OK(tsize .EQ. 0, "missing, 8-bit integer")
  END BLOCK

  ! Test 2: ReadSlab_ with a slab out of bounds
  BLOCK
    REAL(DFP) :: r1(5), r2(5, 5)
    INTEGER(I4B) :: tsize, nrow, ncol

    r1 = -1.0_DFP
    CALL obj%ReadSlab_("/u", 1, 3, r1, tsize)
    CALL OK(tsize .EQ. 0, "out of bounds, rank-1: tsize")
    CALL OK(ALL(r1 .EQ. -1.0_DFP), "out of bounds, rank-1: buffer")

    CALL obj%ReadSlab_("/m", 1, 2, r2, nrow, ncol)
    CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "out of bounds, rank-2")
  END BLOCK

  ! Test 3: ReadSlab returns an array of size 0
  BLOCK
    REAL(DFP), ALLOCATABLE :: r1(:), r2(:, :)

    CALL obj%ReadSlab("/missing", 0, 4, r1)
    CALL OK(SIZE(r1) .EQ. 0, "ReadSlab, missing dataset")

    CALL obj%ReadSlab("/m", 1, 2, r2)
    CALL OK(SIZE(r2) .EQ. 0, "ReadSlab, out of bounds")
  END BLOCK

  CALL e%SetStopOnError(math%yes)
  CALL obj%DEALLOCATE()
END PROGRAM main
