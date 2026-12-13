!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reset the end of file status and parts set by hand
!
! AbstractFile_ is abstract, so FortranFile_ (which extends it) is used.
! AbstractFileDeallocate also resets the end of file status, and the
! path, name, and extension set with the Set methods. The file is
! closed first, because AbstractFileDeallocate does not close it.

PROGRAM main
  USE AbstractFile_Class, ONLY: AbstractFileDeallocate
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE FortranFile_Class, ONLY: FortranFile_
  USE String_Class, ONLY: String
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "./Deallocate_test_2.txt"
  TYPE(FortranFile_) :: obj
  TYPE(String) :: astr, path, fname, ext

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename)

  ! Test 1: the end of file status is true before the reset
  CALL obj%OPEN()
  CALL obj%SetEOFStat(math%yes)
  CALL OK(obj%IsEOF(), "Deallocate: IsEOF true before")
  CALL obj%Delete()
  CALL OK(.NOT. obj%IsOpen(), "Deallocate: file closed by Delete")

  ! Test 2: parts set by hand are reset
  astr = "./out/"
  CALL obj%SetFilePath(astr)
  astr = "data"
  CALL obj%SetFileName(astr)
  astr = ".dat"
  CALL obj%SetFileExt(astr)

  CALL AbstractFileDeallocate(obj)

  CALL OK(.NOT. obj%IsEOF(), "Deallocate: IsEOF false after")
  CALL obj%GetFileParts(path=path, fileName=fname, ext=ext)
  CALL OK(path%Chars() .EQ. "", "Deallocate: path")
  CALL OK(fname%Chars() .EQ. "", "Deallocate: fileName")
  CALL OK(ext%Chars() .EQ. "", "Deallocate: ext")

  ! Test 3: a second call on a reset object changes nothing
  CALL AbstractFileDeallocate(obj, Delete=math%yes)
  CALL OK(.NOT. obj%IsOpen(), "Deallocate twice: IsOpen")
  CALL OK(.NOT. obj%IsEOF(), "Deallocate twice: IsEOF")

  CALL obj%DEALLOCATE()
END PROGRAM main
