!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the mesh ids of the boundary of a boundary condition
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
! The boundary is lines 1 and 2 of square_3x2.h5 (bottom and right
! edges). It has no point mesh.
!
! The tests check that:
!
! - GetMeshID returns [1, 2] for dim = 1,
! - GetMeshID returns an empty array for dim = 0,
! - GetMeshID_ writes the same ids and their number.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE DirichletBC_Class, ONLY: DirichletBC_
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: meshFileName = "./meshdata/square_3x2.h5"
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(MeshSelection_) :: boundary
TYPE(DirichletBC_) :: obj

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1, 2])
CALL boundary%Set()

CALL obj%Initiate(boundary=boundary, dom=dom)

! Test 1: GetMeshID for lines
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ids(:)
  ids = obj%GetMeshID(dim=1_I4B)
  CALL OK(SIZE(ids) .EQ. 2, "GetMeshID(dim=1): size")
  IF (SIZE(ids) .EQ. 2) THEN
    CALL OK(ALL(ids .EQ. [1, 2]), "GetMeshID(dim=1): values")
  END IF
END BLOCK

! Test 2: GetMeshID for points gives an empty array
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ids(:)
  ids = obj%GetMeshID(dim=0_I4B)
  CALL OK(SIZE(ids) .EQ. 0, "GetMeshID(dim=0): empty")
END BLOCK

! Test 3: GetMeshID_ writes into an array of the caller
BLOCK
  INTEGER(I4B) :: ids(10), tsize
  ids = 0
  CALL obj%GetMeshID_(dim=1_I4B, ans=ids, tsize=tsize)
  CALL OK(tsize .EQ. 2, "GetMeshID_(dim=1): tsize")
  CALL OK(ALL(ids(1:2) .EQ. [1, 2]), "GetMeshID_(dim=1): values")

  CALL obj%GetMeshID_(dim=0_I4B, ans=ids, tsize=tsize)
  CALL OK(tsize .EQ. 0, "GetMeshID_(dim=0): tsize")
END BLOCK

CALL obj%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
