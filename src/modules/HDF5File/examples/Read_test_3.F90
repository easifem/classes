!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read a scalar from datasets with one and with several entries
!
! A scalar can be read from a scalar dataset and from an array dataset with
! one entry. In DEBUG mode, Read raises an error if the dataset has more
! entries, and leaves vals unchanged.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "Read_test_3.h5"
  REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
  TYPE(HDF5File_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL obj%WRITE(dsetname="/x1", vals=[4.0_DFP])
  CALL obj%WRITE(dsetname="/x3", vals=[1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL obj%WRITE(dsetname="/n1", vals=[5_I4B])
  CALL obj%WRITE(dsetname="/n3", vals=[1_I4B, 2_I4B, 3_I4B])
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: a rank-1 dataset with one entry is read into a scalar
  BLOCK
    REAL(DFP) :: rval
    INTEGER(I4B) :: ival
    rval = 0.0_DFP
    ival = 0
    CALL obj%READ(dsetname="/x1", vals=rval)
    CALL obj%READ(dsetname="/n1", vals=ival)
    CALL OK(ABS(rval - 4.0_DFP) .LT. tol, "Read: one real entry")
    CALL OK(ival .EQ. 5, "Read: one integer entry")
  END BLOCK

  ! Test 2: three real entries are not a scalar. The scalar is the first
  ! entry of an array, so the test sees a write past it.
  BLOCK
    REAL(DFP) :: rbuf(3)
    INTEGER(I4B) :: nerr
    rbuf = -1.0_DFP
    CALL e%SetStopOnError(math%no)
    nerr = e%GetCounter(EXCEPTION_ERROR)
    CALL obj%READ(dsetname="/x3", vals=rbuf(1))
    CALL OK(e%GetCounter(EXCEPTION_ERROR) .GT. nerr, &
            "Read: error for several real entries")
    CALL OK(ALL(ABS(rbuf + 1.0_DFP) .LT. tol), &
            "Read: real memory unchanged")
    CALL e%SetStopOnError(math%yes)
  END BLOCK

  ! Test 3: the same for integer entries
  BLOCK
    INTEGER(I4B) :: ibuf(3), nerr
    ibuf = -1
    CALL e%SetStopOnError(math%no)
    nerr = e%GetCounter(EXCEPTION_ERROR)
    CALL obj%READ(dsetname="/n3", vals=ibuf(1))
    CALL OK(e%GetCounter(EXCEPTION_ERROR) .GT. nerr, &
            "Read: error for several integer entries")
    CALL OK(ALL(ibuf .EQ. -1), "Read: integer memory unchanged")
    CALL e%SetStopOnError(math%yes)
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
