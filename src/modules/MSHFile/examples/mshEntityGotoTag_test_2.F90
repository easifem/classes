!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: GotoTag returns an error when $Entities is missing
!
! GotoTag rewinds the file and reads it once. It sets error to -2 when
! the file has no "$Entities" line. A second call on the same file
! searches again from the start. The missing tag needs
! `e%SetStopOnError(math%no)`, because GotoTag raises an error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshEntity_Class, ONLY: mshEntity_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshEntity_) :: obj

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

! Test 1: a file without $Entities gives error = -2, on each call
BLOCK
  TYPE(TxtFile_) :: mshfile
  INTEGER(I4B) :: error

  CALL mshfile%Initiate(filename="./meshdata/mshNodes_notag.msh", &
                        status="OLD", action="READ")
  CALL mshfile%OPEN()

  error = 0
  CALL obj%GotoTag(mshFile=mshfile, error=error)
  CALL OK(error .EQ. -2, "GotoTag (no $Entities): error is -2")

  error = 0
  CALL obj%GotoTag(mshFile=mshfile, error=error)
  CALL OK(error .EQ. -2, "GotoTag (no $Entities, again): error is -2")

  CALL mshfile%DEALLOCATE()
END BLOCK

CALL e%SetStopOnError(math%yes)

! Test 2: a second call finds $Entities again from a later position
BLOCK
  TYPE(TxtFile_) :: mshfile
  INTEGER(I4B) :: error, tp, tc, ts, tv

  CALL mshfile%Initiate(filename="./meshdata/mshEntity_data_1.msh", &
                        status="OLD", action="READ")
  CALL mshfile%OPEN()

  CALL obj%GotoTag(mshFile=mshfile, error=error)
  CALL OK(error .EQ. 0, "GotoTag (first call): error is 0")

  CALL obj%GotoTag(mshFile=mshfile, error=error)
  CALL OK(error .EQ. 0, "GotoTag (second call): error is 0")

  READ (mshfile%GetUnitNo(), *) tp, tc, ts, tv
  CALL OK(tp .EQ. 2 .AND. tc .EQ. 1 .AND. ts .EQ. 1 .AND. tv .EQ. 1, &
          "GotoTag (second call): next line holds the entity counts")

  CALL mshfile%DEALLOCATE()
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
