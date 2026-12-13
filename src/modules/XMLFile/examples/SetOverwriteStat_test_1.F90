!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the overwrite status of an XMLFile
!
! SetOverwriteStat sets the flag that IsOverwrite returns. Open uses it
! for a new file: status REPLACE when the flag is true, NEW otherwise.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

TYPE(XMLFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(filename="./XMLFile_data_1.xml", mode="READ")

! Test 1: a file in mode READ is not overwritable
BLOCK
  CALL OK(.NOT. obj%IsOverwrite(), &
          "IsOverwrite: false after Initiate (READ)")
END BLOCK

! Test 2: SetOverwriteStat true
BLOCK
  CALL obj%SetOverwriteStat(math%yes)
  CALL OK(obj%IsOverwrite(), "SetOverwriteStat(true): IsOverwrite")
END BLOCK

! Test 3: SetOverwriteStat false
BLOCK
  CALL obj%SetOverwriteStat(math%no)
  CALL OK(.NOT. obj%IsOverwrite(), &
          "SetOverwriteStat(false): not IsOverwrite")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
