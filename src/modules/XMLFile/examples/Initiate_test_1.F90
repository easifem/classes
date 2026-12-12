!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate an XMLFile in the modes READ, WRITE, OVERWRITE, NEW
!
! Initiate sets the file name and the read, write, new and overwrite
! flags from the mode. It allocates the root tag. It does not open the
! file: call Open after it. READ, WRITE and OVERWRITE need an existing
! file. NEW does not. The file is always formatted.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: dataFile = "./XMLFile_data_1.xml"

CALL e%SetQuietMode(math%yes)

! Test 1: mode NEW for a file that does not exist yet
BLOCK
  TYPE(XMLFile_) :: obj
  CALL obj%Initiate(filename="./Initiate_test_1_out.xml", mode="NEW")
  CALL OK(obj%isInitiated, "Initiate (NEW): isInitiated")
  CALL OK(ASSOCIATED(obj%root), "Initiate (NEW): root is allocated")
  CALL OK(.NOT. obj%IsOpen(), "Initiate (NEW): not open yet")
  CALL OK(obj%IsRead(), "Initiate (NEW): IsRead")
  CALL OK(obj%IsWrite(), "Initiate (NEW): IsWrite")
  CALL OK(obj%IsNew(), "Initiate (NEW): IsNew")
  CALL OK(obj%IsOverwrite(), "Initiate (NEW): IsOverwrite")
  CALL OK(obj%IsFormatted(), "Initiate (NEW): IsFormatted")
  CALL OK(obj%GetFileName() == "Initiate_test_1_out", &
          "Initiate (NEW): file name without extension")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: mode READ (lower case is accepted) for an existing file
BLOCK
  TYPE(XMLFile_) :: obj
  CALL obj%Initiate(filename=dataFile, mode="read")
  CALL OK(obj%IsRead(), "Initiate (READ): IsRead")
  CALL OK(.NOT. obj%IsWrite(), "Initiate (READ): not IsWrite")
  CALL OK(.NOT. obj%IsNew(), "Initiate (READ): not IsNew")
  CALL OK(.NOT. obj%IsOverwrite(), "Initiate (READ): not IsOverwrite")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: mode WRITE for an existing file
BLOCK
  TYPE(XMLFile_) :: obj
  CALL obj%Initiate(filename=dataFile, mode="WRITE")
  CALL OK(obj%IsWrite(), "Initiate (WRITE): IsWrite")
  CALL OK(.NOT. obj%IsRead(), "Initiate (WRITE): not IsRead")
  CALL OK(.NOT. obj%IsNew(), "Initiate (WRITE): not IsNew")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: mode OVERWRITE for an existing file
BLOCK
  TYPE(XMLFile_) :: obj
  CALL obj%Initiate(filename=dataFile, mode="OVERWRITE")
  CALL OK(obj%IsRead(), "Initiate (OVERWRITE): IsRead")
  CALL OK(obj%IsWrite(), "Initiate (OVERWRITE): IsWrite")
  CALL OK(obj%IsOverwrite(), "Initiate (OVERWRITE): IsOverwrite")
  CALL OK(.NOT. obj%IsNew(), "Initiate (OVERWRITE): not IsNew")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
