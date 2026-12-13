!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate an XMLFile, with and without deleting the file
!
! Deallocate frees the root tag and resets the object. It closes the
! file, or deletes it when delete is true.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
USE XMLFile_Class, ONLY: XMLFile_
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

! Test 1: Deallocate with delete removes the file
BLOCK
  TYPE(XMLFile_) :: obj
  CHARACTER(*), PARAMETER :: fname = "./Deallocate_test_1_out.xml"
  LOGICAL(LGT) :: exists

  CALL obj%Initiate(filename=fname, mode="NEW")
  CALL obj%OPEN()
  CALL obj%DEALLOCATE(delete=math%yes)

  CALL OK(.NOT. obj%isInitiated, "Deallocate (delete): not isInitiated")
  CALL OK(.NOT. ASSOCIATED(obj%root), "Deallocate (delete): root is null")
  CALL OK(obj%unitNo .EQ. -1, "Deallocate (delete): unitNo is -1")
  CALL OK(.NOT. obj%IsOpen(), "Deallocate (delete): not IsOpen")
  CALL OK(.NOT. obj%IsNew(), "Deallocate (delete): not IsNew")
  CALL OK(.NOT. obj%IsOverwrite(), &
          "Deallocate (delete): not IsOverwrite")
  INQUIRE (FILE=fname, EXIST=exists)
  CALL OK(.NOT. exists, "Deallocate (delete): file is deleted")
END BLOCK

! Test 2: Deallocate without delete keeps the file
BLOCK
  TYPE(XMLFile_) :: obj
  CHARACTER(*), PARAMETER :: fname = "./XMLFile_data_1.xml"
  LOGICAL(LGT) :: exists

  CALL obj%Initiate(filename=fname, mode="READ")
  CALL obj%OPEN()
  CALL obj%DEALLOCATE()

  CALL OK(.NOT. obj%isInitiated, "Deallocate: not isInitiated")
  CALL OK(.NOT. obj%IsOpen(), "Deallocate: not IsOpen")
  INQUIRE (FILE=fname, EXIST=exists)
  CALL OK(exists, "Deallocate: file is kept")
END BLOCK

! Test 3: the object can be initiated again after Deallocate
BLOCK
  TYPE(XMLFile_) :: obj
  CALL obj%Initiate(filename="./XMLFile_data_1.xml", mode="READ")
  CALL obj%DEALLOCATE()
  CALL obj%Initiate(filename="./XMLFile_data_1.xml", mode="READ")
  CALL OK(obj%isInitiated, "Deallocate then Initiate: isInitiated")
  CALL OK(ASSOCIATED(obj%root), &
          "Deallocate then Initiate: root is allocated")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
