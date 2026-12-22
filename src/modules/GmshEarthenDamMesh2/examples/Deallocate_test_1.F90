!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate an earthen dam model
!
! Deallocate should bring the object back to its default state:
! recombineAll is .FALSE., filename is empty, and points, lines,
! surfaces and physicalGroups are not allocated. The test writes the
! state with Display to a text file and reads it back.
!
! The model is read from the table [dam] of GmshEarthenDamMesh2.toml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshEarthenDamMesh2_Class, ONLY: GmshEarthenDamMesh2_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./GmshEarthenDamMesh2.toml"
CHARACTER(*), PARAMETER :: fname = "./Deallocate_test_1_out.txt"
TYPE(GmshEarthenDamMesh2_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%ImportFromToml(tomlName="dam", filename=filename)

! Test 1: default state after Deallocate
BLOCK
  TYPE(TxtFile_) :: afile
  TYPE(String), ALLOCATABLE :: lines(:)
  CHARACTER(:), ALLOCATABLE :: txt
  INTEGER(I4B) :: ii

  CALL obj%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="REPLACE", action="WRITE")
  CALL afile%OPEN()
  CALL obj%Display(msg="dam:", unitno=afile%GetUnitNo())
  CALL afile%DEALLOCATE()

  CALL afile%Initiate(filename=fname, status="OLD", action="READ")
  CALL afile%OPEN()
  CALL afile%READ(val=lines)
  CALL afile%DEALLOCATE(Delete=math%yes)

  txt = ""
  DO ii = 1, SIZE(lines)
    txt = txt//" "//TRIM(ADJUSTL(lines(ii)%chars()))
  END DO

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
