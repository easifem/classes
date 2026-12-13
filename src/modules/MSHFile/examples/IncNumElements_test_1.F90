!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Increase the element counter of a physical group
!
! IncNumElements adds `incr` (default 1) to the element counter of a
! physical group. getNumElements returns the counters of all groups.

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

! Test 1: default increment is one
BLOCK
  CALL obj%IncNumElements(indx=2)
  CALL obj%IncNumElements(indx=2)
  CALL OK(ALL(obj%getNumElements() .EQ. [0, 2, 0, 0, 0, 0]), &
          "IncNumElements: default increment")
END BLOCK

! Test 2: a given increment
BLOCK
  CALL obj%IncNumElements(indx=6, incr=10)
  CALL OK(ALL(obj%getNumElements() .EQ. [0, 2, 0, 0, 0, 10]), &
          "IncNumElements: incr=10")
END BLOCK

! Test 3: the node counters do not change
BLOCK
  CALL OK(ALL(obj%getNumNodes() .EQ. 0), &
          "IncNumElements: node counters unchanged")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
