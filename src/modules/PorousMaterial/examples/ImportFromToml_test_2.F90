!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a list of porous materials from a toml file
!
! PorousMaterialImportFromToml(obj, tomlName, filename, tsize)
! (obj_ImportFromToml3) reads the table [kernel] of PorousMaterial.toml.
! The key porousMaterialNames lists the sub-tables to read. The routine
! reallocates obj to that size and reads one material per sub-table.
! The name of each material is the name of its sub-table, not the
! value of its name key.
!
! The tests check:
!
! - tsize and the size of obj,
! - the material names,
! - the capillary model of each material (sand has one, clay not).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE PorousMaterial_Class, ONLY: PorousMaterial_
USE PorousMaterial_Class, ONLY: PorousMaterialDeallocate
USE PorousMaterial_Class, ONLY: PorousMaterialImportFromToml
USE PorousMaterial_Class, ONLY: PorousMaterialPointer_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(PorousMaterialPointer_), ALLOCATABLE :: obj(:)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL PorousMaterialImportFromToml(obj=obj, tomlName="kernel", &
                                  filename="./PorousMaterial.toml", &
                                  tsize=tsize)

! Test 1: sizes
BLOCK
  CALL OK(tsize .EQ. 2, "ImportFromToml3: tsize = 2")
  CALL OK(ALLOCATED(obj), "ImportFromToml3: obj allocated")
  CALL OK(SIZE(obj) .EQ. 2, "ImportFromToml3: SIZE(obj) = 2")
  CALL OK(ASSOCIATED(obj(1)%ptr) .AND. ASSOCIATED(obj(2)%ptr), &
          "ImportFromToml3: pointers associated")
END BLOCK

! Test 2: names come from the sub-table names
BLOCK
  CALL OK(HasLine(obj(1)%ptr, "name: sand"), "ImportFromToml3: name 1")
  CALL OK(HasLine(obj(2)%ptr, "name: clay"), "ImportFromToml3: name 2")
END BLOCK

! Test 3: models
BLOCK
  CALL OK(ASSOCIATED(obj(1)%ptr%GetStressStrainModelPointer()) .AND. &
          ASSOCIATED(obj(2)%ptr%GetStressStrainModelPointer()), &
          "ImportFromToml3: stressStrainModel of both")
  CALL OK(obj(1)%ptr%IsCapillaryModelAssociated(), &
          "ImportFromToml3: sand has capillaryModel")
  CALL OK(.NOT. obj(2)%ptr%IsCapillaryModelAssociated(), &
          "ImportFromToml3: clay has no capillaryModel")
END BLOCK

CALL PorousMaterialDeallocate(obj)

CONTAINS

! Returns true if Display of mat writes a line equal to text
FUNCTION HasLine(mat, text) RESULT(ans)
  CLASS(PorousMaterial_), INTENT(INOUT) :: mat
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL :: ans
  CHARACTER(80) :: line, iomsg
  INTEGER(I4B) :: iunit, ios

  ans = .FALSE.
  OPEN (NEWUNIT=iunit, STATUS="SCRATCH", ACTION="READWRITE")
  CALL mat%Display(msg="material", unitNo=iunit)
  REWIND (iunit)
  readLoop: DO
    READ (iunit, "(A)", IOSTAT=ios, IOMSG=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (line .EQ. text) ans = .TRUE.
  END DO readLoop
  CLOSE (iunit)
END FUNCTION HasLine

END PROGRAM main
