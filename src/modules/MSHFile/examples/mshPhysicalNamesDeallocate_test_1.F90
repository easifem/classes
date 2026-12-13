!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate the data of mshPhysicalNames_
!
! Deallocate frees all arrays and sets isInitiated to false. After it,
! the object has no physical groups.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshPhysicalNames_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename="./meshdata/physical_names.msh", &
                      status="OLD", action="READ")
CALL mshFile%OPEN()
CALL obj%READ(mshFile=mshFile, error=error)
CALL mshFile%DEALLOCATE()

! Test 1: Deallocate empties the object
BLOCK
  CALL OK(obj%getTotalPhysicalEntities() .EQ. 6, &
          "Deallocate: six groups before")
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated, "Deallocate: isInitiated is false")
  CALL OK(obj%getTotalPhysicalEntities() .EQ. 0, &
          "Deallocate: no groups after")
  CALL OK(obj%getTotalPhysicalEntities([2]) .EQ. 0, &
          "Deallocate: no surface groups after")
END BLOCK

! Test 2: Deallocate on an empty object does nothing
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated, "Deallocate: twice is safe")
END BLOCK

END PROGRAM main
