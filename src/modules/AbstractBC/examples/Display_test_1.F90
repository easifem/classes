!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the content of a boundary condition
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
! The boundary is line 1 of square_3x2.h5 (the bottom edge).
!
! Display writes to the unit `unitNo`, here a text file. For an object
! that is not initiated it writes only the message and isInit. For an
! initiated object it also writes the name, idof, the nodal value type,
! the boundary and the value.
!
! The tests check that the first line that is not blank holds the
! message, and that an initiated object gives more lines than a new one.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshFileName = "./meshdata/square_3x2.h5"
CHARACTER(*), PARAMETER :: outFileName = "./Display_test_1.txt"
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(MeshSelection_) :: boundary
TYPE(DirichletBC_) :: obj
INTEGER(I4B) :: nNew, nInit

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1])
CALL boundary%Set()

! Test 1: an object that is not initiated
BLOCK
  CHARACTER(256) :: text
  CALL DisplayToFile(nlines=nNew, text=text)
  CALL OK(INDEX(text, "bc:") .GT. 0, "new object: message is written")
END BLOCK

! Test 2: an initiated constant condition
BLOCK
  CHARACTER(256) :: text
  CALL obj%Initiate(boundary=boundary, dom=dom, name="bottom", &
                    nodalValueType=fevaropt%constant)
  CALL obj%Set(constantNodalValue=1.0_DFP)
  CALL DisplayToFile(nlines=nInit, text=text)
  CALL OK(INDEX(text, "bc:") .GT. 0, "initiated: message is written")
  CALL OK(nInit .GT. nNew, "initiated: more lines than a new object")
END BLOCK

CALL obj%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! Display obj to the file, then count its lines. text is the first
! line that is not blank.
SUBROUTINE DisplayToFile(nlines, text)
  INTEGER(I4B), INTENT(OUT) :: nlines
  CHARACTER(*), INTENT(OUT) :: text
  INTEGER(I4B) :: unitNo, ios
  CHARACTER(256) :: aline, iomsg

  OPEN (newunit=unitNo, file=outFileName, status="REPLACE", &
        action="WRITE")
  CALL obj%Display(msg="bc:", unitNo=unitNo)
  CLOSE (unitNo)

  nlines = 0
  text = ""
  OPEN (newunit=unitNo, file=outFileName, status="OLD", action="READ")
  readLoop: DO
    READ (unitNo, "(A)", iostat=ios, iomsg=iomsg) aline
    IF (ios .NE. 0) EXIT readLoop
    nlines = nlines + 1
    IF (LEN_TRIM(text) .EQ. 0) text = aline
  END DO readLoop
  CLOSE (unitNo)
END SUBROUTINE DisplayToFile

END PROGRAM main
