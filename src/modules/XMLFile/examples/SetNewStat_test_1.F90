!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the new status of an XMLFile
!
! SetNewStat sets the flag that IsNew returns. Open uses it to pick
! the status of the file: OLD when the flag is false.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

TYPE(XMLFile_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(filename="./XMLFile_data_1.xml", mode="READ")

! Test 1: a file in mode READ is not new
BLOCK
  CALL OK(.NOT. obj%IsNew(), "IsNew: false after Initiate (READ)")
END BLOCK

! Test 2: SetNewStat true
BLOCK
  CALL obj%SetNewStat(math%yes)
  CALL OK(obj%IsNew(), "SetNewStat(true): IsNew")
END BLOCK

! Test 3: SetNewStat false
BLOCK
  CALL obj%SetNewStat(math%no)
  CALL OK(.NOT. obj%IsNew(), "SetNewStat(false): not IsNew")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
