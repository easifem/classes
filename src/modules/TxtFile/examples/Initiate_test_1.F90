!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a TxtFile for reading and for writing
!
! Initiate sets the file name, status and action. It does not open
! the file: call Open after it. A file to read must exist, so pass
! status="OLD". A file to write is created with status="REPLACE".

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(TxtFile_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: Initiate an existing file for reading
BLOCK
  CALL obj%Initiate(filename="./TxtFile_data_1.txt", status="OLD", &
                    action="READ")
  CALL OK(obj%IsInitiated(), "Initiate (READ): IsInitiated")
  CALL OK(.NOT. obj%IsOpen(), "Initiate (READ): not open yet")
  CALL OK(obj%IsRead(), "Initiate (READ): IsRead")
  CALL OK(.NOT. obj%IsWrite(), "Initiate (READ): not IsWrite")
  CALL OK(obj%IsFormatted(), "Initiate (READ): IsFormatted")
  CALL OK(.NOT. obj%IsDirect(), "Initiate (READ): sequential")

  CALL obj%OPEN()
  CALL OK(obj%IsOpen(), "Open (READ): IsOpen")

  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate (READ): not IsInitiated")
END BLOCK

! Test 2: Initiate a new file for writing; ACCESS and FORM are ignored
BLOCK
  CALL obj%Initiate(filename="./Initiate_test_1_out.txt", &
                    status="REPLACE", action="WRITE", &
                    access="DIRECT", form="UNFORMATTED")
  CALL OK(obj%IsWrite(), "Initiate (WRITE): IsWrite")
  CALL OK(.NOT. obj%IsRead(), "Initiate (WRITE): not IsRead")
  CALL OK(obj%IsFormatted(), "Initiate (WRITE): FORM is ignored")
  CALL OK(.NOT. obj%IsDirect(), "Initiate (WRITE): ACCESS is ignored")

  CALL obj%OPEN()
  CALL OK(obj%IsOpen(), "Open (WRITE): IsOpen")

  CALL obj%DEALLOCATE(delete=math%yes)
  CALL OK(.NOT. obj%IsInitiated(), &
          "Deallocate (WRITE, delete): not IsInitiated")
  CALL OK(.NOT. obj%IsOpen(), "Deallocate (WRITE, delete): not IsOpen")
END BLOCK

END PROGRAM main
