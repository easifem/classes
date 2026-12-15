!> author: Vikas Sharma, Ph. D.
! date: 2026-10-27
! summary: Set and get the end of file status
!
! AbstractFile_ is abstract, so FortranFile_ (which extends it) is used.
! SetEOFStat needs an open file. In a debug build it raises an error
! for a closed file. The test turns off stop-on-error for that call, so
! the program goes on. Open resets the status to false.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
  USE FortranFile_Class, ONLY: FortranFile_
  USE GlobalData, ONLY: I4B
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "./SetEOFStat_test_1.txt"
  TYPE(FortranFile_) :: obj
  INTEGER(I4B) :: nerr

  CALL e%SetQuietMode(math%yes)

  CALL obj%Initiate(filename=filename)
  CALL OK(.NOT. obj%IsEOF(), "IsEOF: default")

  CALL e%SetStopOnError(math%no)
  nerr = e%GetCounter(EXCEPTION_ERROR)
  CALL obj%SetEOFStat(math%yes)
  CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
          "SetEOFStat: error on closed file")
  CALL e%SetStopOnError(math%yes)

  CALL obj%OPEN()
  CALL OK(.NOT. obj%IsEOF(), "IsEOF: false after Open")
  CALL obj%SetEOFStat(math%yes)
  CALL OK(obj%IsEOF(), "SetEOFStat: true")
  CALL obj%SetEOFStat(math%no)
  CALL OK(.NOT. obj%IsEOF(), "SetEOFStat: false")

  CALL obj%Delete()
  CALL obj%DEALLOCATE()
END PROGRAM main
