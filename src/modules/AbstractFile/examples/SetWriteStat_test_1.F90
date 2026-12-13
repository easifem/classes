!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the write access status
!
! AbstractFile_ is abstract, so FortranFile_ (which extends it) is used.
! A file initiated with action "READ" has read access only.
! SetWriteStat and SetReadStat change one status each, and the file
! must be closed when they are called.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE FortranFile_Class, ONLY: FortranFile_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "./SetWriteStat_test_1.txt"
  TYPE(FortranFile_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! A read only file needs status "OLD". The file is never opened in
  ! this test, so it does not have to exist.
  CALL obj%Initiate(filename=filename, action="READ", status="OLD")

  ! Test 1: action READ gives read access only
  CALL OK(obj%IsRead(), "IsRead: READ")
  CALL OK(.NOT. obj%IsWrite(), "IsWrite: READ")

  ! Test 2: SetWriteStat true changes only the write status
  CALL obj%SetWriteStat(math%yes)
  CALL OK(obj%IsWrite(), "SetWriteStat: true")
  CALL OK(obj%IsRead(), "SetWriteStat: read status kept")

  ! Test 3: SetReadStat false changes only the read status
  CALL obj%SetReadStat(math%no)
  CALL OK(.NOT. obj%IsRead(), "SetReadStat: false")
  CALL OK(obj%IsWrite(), "SetReadStat: write status kept")

  ! Test 4: SetWriteStat false
  CALL obj%SetWriteStat(math%no)
  CALL OK(.NOT. obj%IsWrite(), "SetWriteStat: false")

  CALL obj%DEALLOCATE()
END PROGRAM main
