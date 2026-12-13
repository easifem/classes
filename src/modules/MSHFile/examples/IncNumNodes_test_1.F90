!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Increase the node counter of a physical group
!
! IncNumNodes adds `incr` (default 1) to the node counter of a
! physical group. getNumNodes returns the counters of all groups.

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
  CALL obj%IncNumNodes(indx=1)
  CALL OK(ALL(obj%getNumNodes() .EQ. [1, 0, 0, 0, 0, 0]), &
          "IncNumNodes: default increment")
END BLOCK

! Test 2: a given increment
BLOCK
  CALL obj%IncNumNodes(indx=4, incr=25)
  CALL obj%IncNumNodes(indx=4, incr=5)
  CALL OK(ALL(obj%getNumNodes() .EQ. [1, 0, 0, 30, 0, 0]), &
          "IncNumNodes: incr=25 then incr=5")
END BLOCK

! Test 3: the element counters do not change
BLOCK
  CALL OK(ALL(obj%getNumElements() .EQ. 0), &
          "IncNumNodes: element counters unchanged")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
