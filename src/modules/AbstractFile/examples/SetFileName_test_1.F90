!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the name and the extension of a file one at a time
!
! AbstractFile_ is abstract, so FortranFile_ (which extends it) is used.
! SetFileName changes only the name, and SetFileExt changes only the
! extension. GetFilePath, GetFileName, and GetFileExt return the parts.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE FortranFile_Class, ONLY: FortranFile_
  USE String_Class, ONLY: String
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "./SetFileName_test_1.txt"
  TYPE(FortranFile_) :: obj
  TYPE(String) :: astr

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename)

  ! Test 1: SetFileName changes only the name
  BLOCK
    TYPE(String) :: path, fname, ext

    astr = "result"
    CALL obj%SetFileName(astr)
    path = obj%GetFilePath()
    fname = obj%GetFileName()
    ext = obj%GetFileExt()
    CALL OK(fname%Chars() .EQ. "result", "SetFileName: name")
    CALL OK(path%Chars() .EQ. "./", "SetFileName: path kept")
    CALL OK(ext%Chars() .EQ. ".txt", "SetFileName: ext kept")
  END BLOCK

  ! Test 2: SetFileExt changes only the extension
  BLOCK
    TYPE(String) :: path, fname, ext

    astr = ".csv"
    CALL obj%SetFileExt(astr)
    path = obj%GetFilePath()
    fname = obj%GetFileName()
    ext = obj%GetFileExt()
    CALL OK(ext%Chars() .EQ. ".csv", "SetFileExt: ext")
    CALL OK(fname%Chars() .EQ. "result", "SetFileExt: name kept")
    CALL OK(path%Chars() .EQ. "./", "SetFileExt: path kept")
  END BLOCK

  ! Test 3: an empty extension is stored as an empty string
  BLOCK
    TYPE(String) :: ext

    astr = ""
    CALL obj%SetFileExt(astr)
    ext = obj%GetFileExt()
    CALL OK(ext%Chars() .EQ. "", "SetFileExt: empty ext")
  END BLOCK

  ! Test 4: setting the name and extension does not open the file
  CALL OK(.NOT. obj%IsOpen(), "SetFileName: file stays closed")

  CALL obj%DEALLOCATE()
END PROGRAM main
