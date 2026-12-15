!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Read a string into character variables of different lengths
!
! The character variable must be at least as long as the dataset. A longer
! variable is padded with blanks. In DEBUG mode, Read raises an error for a
! shorter variable, and leaves it unchanged.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "Read_test_4.h5"
  CHARACTER(*), PARAMETER :: text = "0123456789"
  TYPE(HDF5File_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL obj%WRITE(dsetname="/text", vals=text)
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: the variable has the length of the dataset
  BLOCK
    CHARACTER(10) :: s
    s = REPEAT("#", 10)
    CALL obj%READ(dsetname="/text", vals=s)
    CALL OK(s .EQ. text, "Read: equal length")
  END BLOCK

  ! Test 2: the rest of a longer variable is blank
  BLOCK
    CHARACTER(14) :: s
    s = REPEAT("#", 14)
    CALL obj%READ(dsetname="/text", vals=s)
    CALL OK(s(1:10) .EQ. text, "Read: longer variable")
    CALL OK(s(11:14) .EQ. "    ", "Read: padded with blanks")
  END BLOCK

  ! Test 3: a shorter variable is an error. It is the first part of a
  ! longer buffer, so the test sees a write past it.
  BLOCK
    CHARACTER(20) :: buf
    INTEGER(I4B) :: nerr
    buf = REPEAT("#", 20)
    CALL e%SetStopOnError(math%no)
    nerr = e%GetCounter(EXCEPTION_ERROR)
    CALL obj%READ(dsetname="/text", vals=buf(1:4))
    CALL OK(e%GetCounter(EXCEPTION_ERROR) .GT. nerr, &
            "Read: error for a shorter variable")
    CALL OK(buf .EQ. REPEAT("#", 20), "Read: memory unchanged")
    CALL e%SetStopOnError(math%yes)
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
