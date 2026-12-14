!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ImportFromToml of MeshSelection_ with a toml table
!
! The tables are read from ./toml/ImportFromToml_test_2.toml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE MeshSelection_Class, ONLY: MeshSelection_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./toml/ImportFromToml_test_2.toml"
TYPE(MeshSelection_) :: obj
TYPE(toml_table), ALLOCATABLE :: table
TYPE(toml_table), POINTER :: node
INTEGER(I4B) :: ans(8), tsize

CALL e%SetQuietMode(math%yes)
CALL GetValue(table=table, filename=filename)

! Test 1: a second import replaces the data of the first one
BLOCK
  node => NULL()
  CALL toml_get(table, "old", node, requested=.FALSE.)
  CALL obj%ImportFromToml(table=node)
  CALL OK(ALL(obj%GetMeshID(dim=1) .EQ. [9]), "old: meshID line")

  node => NULL()
  CALL toml_get(table, "new", node, requested=.FALSE.)
  CALL obj%ImportFromToml(table=node)
  CALL OK(obj%IsInitiated(), "new: IsInitiated")
  CALL OK(ALL(obj%GetMeshID(dim=1) .EQ. [2, 5, 6, 7]), &
          "new: replaces old data, sorted and unique")
  CALL OK(ALL(obj%GetMeshID(dim=2) .EQ. [4]), "new: meshID surface")
  CALL OK(.NOT. obj%IsMeshIDAllocated(dim=0), "new: no point list")
END BLOCK

! Test 2: the flags of absent tables are false
BLOCK
  CALL OK(obj%IsSelectionByMeshID(), "new: meshID flag")
  CALL OK(.NOT. obj%IsSelectionByElemNum(), "new: elemNum flag")
  CALL OK(.NOT. obj%IsSelectionByNodeNum(), "new: nodeNum flag")
  CALL OK(.NOT. obj%IsSelectionByBox(), "new: box flag")
END BLOCK

! Test 3: a table without lists gives an empty selection
BLOCK
  node => NULL()
  CALL toml_get(table, "empty", node, requested=.FALSE.)
  CALL obj%ImportFromToml(table=node)
  CALL OK(obj%IsInitiated(), "empty: IsInitiated")
  CALL OK(.NOT. obj%IsSelectionByMeshID(), "empty: meshID flag")
  CALL OK(.NOT. obj%IsMeshIDAllocated(dim=1), "empty: old data removed")
END BLOCK

! Test 4: a table which is present sets its flag, even if it is false
BLOCK
  node => NULL()
  CALL toml_get(table, "elemOnly", node, requested=.FALSE.)
  CALL obj%ImportFromToml(table=node)
  CALL OK(obj%IsSelectionByElemNum(), "elemOnly: table sets flag")
  CALL OK(.NOT. obj%IsSelectionByMeshID(), "elemOnly: meshID flag")
  CALL obj%GetElemNum(dim=2, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 2, "elemOnly: size")
  CALL OK(ALL(ans(1:tsize) .EQ. [1, 3]), "elemOnly: values")
END BLOCK

node => NULL()
DEALLOCATE (table)
CALL obj%DEALLOCATE()
END PROGRAM main
