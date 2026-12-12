!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing IsInitiated method of TimeOpt class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE TimeOpt_Class, ONLY: TimeOpt_
USE tomlf, ONLY: toml_table
IMPLICIT NONE

TYPE(TimeOpt_) :: obj
TYPE(toml_table) :: table

CALL e%SetQuietMode(math%yes)

! Test 1: a new object is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "IsInitiated new object")
END BLOCK

! Test 2: ImportFromToml initiates the object
BLOCK
  CALL obj%ImportFromToml(table=table)
  CALL OK(obj%IsInitiated(), "IsInitiated after ImportFromToml")
END BLOCK

! Test 3: Deallocate clears the flag
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "IsInitiated after Deallocate")
END BLOCK
END PROGRAM main
