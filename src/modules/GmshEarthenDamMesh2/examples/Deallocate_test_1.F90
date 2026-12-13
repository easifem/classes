!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate an earthen dam model
!
! Deallocate should bring the object back to its default state:
! recombineAll is .FALSE., filename is empty, and points, lines,
! surfaces and physicalGroups are not allocated. The test reads the
! state back with Display.
!
! The model is read from the table [dam] of GmshEarthenDamMesh2.toml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshEarthenDamMesh2_Class, ONLY: GmshEarthenDamMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshEarthenDamMesh2.toml"
TYPE(GmshEarthenDamMesh2_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="dam", filename=filename)

! Test 1: default state after Deallocate
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(512) :: line, iomsg
  CHARACTER(:), ALLOCATABLE :: txt

  CALL obj%DEALLOCATE()

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="dam:", unitno=unitno)
  REWIND (unitno)
  txt = ""
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    txt = txt//" "//TRIM(ADJUSTL(line))
  END DO readloop
  CLOSE (unitno)

  CALL OK(INDEX(txt, "recombineAll: FALSE") .GT. 0, &
          "recombineAll is false")
  CALL OK(INDEX(txt, "EarthenDamMesh2_test.msh") .EQ. 0, &
          "filename is cleared")
  CALL OK(INDEX(txt, "points ALLOCATED: FALSE") .GT. 0, &
          "points are deallocated")
  CALL OK(INDEX(txt, "lines ALLOCATED: FALSE") .GT. 0, &
          "lines are deallocated")
  CALL OK(INDEX(txt, "surfaces ALLOCATED: FALSE") .GT. 0, &
          "surfaces are deallocated")
  CALL OK(INDEX(txt, "physicalGroups ALLOCATED: FALSE") .GT. 0, &
          "physicalGroups are deallocated")
END BLOCK

! Test 2: the object can be imported again after Deallocate
BLOCK
  CALL obj%ImportFromToml(tomlName="empty", filename=filename)
  CALL OK(.TRUE., "second import does not crash")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
