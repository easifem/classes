!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetMeshID_ of MeshSelection_
!
! GetMeshID_ writes the mesh IDs of a dimension into ans, which the
! caller allocates. It does not allocate ans.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MeshSelection_Class, ONLY: MeshSelection_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MeshSelection_) :: obj
INTEGER(I4B) :: ans(8), tsize

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate()
CALL obj%Add(dim=0, meshID=[4, 2, 4])
CALL obj%Add(dim=1, meshID=[1])
CALL obj%Add(dim=3, meshID=[6, 5])

! Test 1: the list of each dimension, as added
BLOCK
  CALL obj%GetMeshID_(dim=0, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 3, "dim=0: size")
  CALL OK(ALL(ans(1:tsize) .EQ. [4, 2, 4]), "dim=0: values")

  CALL obj%GetMeshID_(dim=1, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 1, "dim=1: size")
  CALL OK(ans(1) .EQ. 1, "dim=1: values")

  CALL obj%GetMeshID_(dim=3, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 2, "dim=3: size")
  CALL OK(ALL(ans(1:tsize) .EQ. [6, 5]), "dim=3: values")
END BLOCK

! Test 2: after Set the list is sorted and unique
BLOCK
  CALL obj%Set()
  CALL obj%GetMeshID_(dim=0, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 2, "Set: size")
  CALL OK(ALL(ans(1:tsize) .EQ. [2, 4]), "Set: values")
END BLOCK

! Test 3: same result as GetMeshID
BLOCK
  INTEGER(I4B), ALLOCATABLE :: expected(:)

  expected = obj%GetMeshID(dim=3)
  CALL obj%GetMeshID_(dim=3, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. SIZE(expected), "GetMeshID: same size")
  CALL OK(ALL(ans(1:tsize) .EQ. expected), "GetMeshID: same values")
END BLOCK

! Test 4: tsize is zero for an empty list and for an unknown dim
BLOCK
  CALL obj%GetMeshID_(dim=2, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 0, "empty list: tsize")

  CALL obj%GetMeshID_(dim=4, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 0, "unknown dim: tsize")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
