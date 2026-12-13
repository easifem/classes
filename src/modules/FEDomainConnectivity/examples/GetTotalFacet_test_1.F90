!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Facet to cell getters of an object with no facet data
!
! GetTotalFacet returns the number of facets in the facet to cell data.
! Before the facet data is made it is zero, and the getters that return
! the data of all facets return empty arrays:
!
! - MasterCellNumber(), SlaveCellNumber(): cell numbers;
! - MasterFacetLocalID(), SlaveFacetLocalID(): local facet numbers;
! - GlobalFacetID(): facet element numbers;
! - MasterDimTag(isTranspose), SlaveDimTag(isTranspose): dim and entity
!   number of the mesh of the cell.
!
! The subroutines GetMasterCellNumber and the like leave their output
! as it is.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomainConnectivity_Class, ONLY: FEDomainConnectivity_
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK

IMPLICIT NONE

TYPE(FEDomainConnectivity_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

! Test 1: number of facets
BLOCK
  CALL OK(obj%GetTotalFacet() .EQ. 0_I4B, "GetTotalFacet: zero")
  CALL OK(.NOT. obj%isFacetToCell, "isFacetToCell: false")
END BLOCK

! Test 2: cell numbers, local facet numbers and facet numbers
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:)

  ans = obj%MasterCellNumber()
  CALL OK(SIZE(ans) .EQ. 0_I4B, "MasterCellNumber: empty")
  ans = obj%SlaveCellNumber()
  CALL OK(SIZE(ans) .EQ. 0_I4B, "SlaveCellNumber: empty")
  ans = obj%MasterFacetLocalID()
  CALL OK(SIZE(ans) .EQ. 0_I4B, "MasterFacetLocalID: empty")
  ans = obj%SlaveFacetLocalID()
  CALL OK(SIZE(ans) .EQ. 0_I4B, "SlaveFacetLocalID: empty")
  ans = obj%GlobalFacetID()
  CALL OK(SIZE(ans) .EQ. 0_I4B, "GlobalFacetID: empty")
END BLOCK

! Test 3: dim and entity number of master and slave cells
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:, :)

  ans = obj%MasterDimTag(isTranspose=math%no)
  CALL OK(SIZE(ans) .EQ. 0_I4B, "MasterDimTag: empty")
  ans = obj%MasterDimTag(isTranspose=math%yes)
  CALL OK(SIZE(ans) .EQ. 0_I4B, "MasterDimTag transpose: empty")
  ans = obj%SlaveDimTag(isTranspose=math%no)
  CALL OK(SIZE(ans) .EQ. 0_I4B, "SlaveDimTag: empty")
  ans = obj%SlaveDimTag(isTranspose=math%yes)
  CALL OK(SIZE(ans) .EQ. 0_I4B, "SlaveDimTag transpose: empty")
END BLOCK

! Test 4: the Get subroutines leave their output as it is
BLOCK
  INTEGER(I4B) :: val(3), val2(2, 3)

  val = -1
  CALL obj%GetMasterCellNumber(VALUE=val)
  CALL obj%GetSlaveCellNumber(VALUE=val)
  CALL obj%GetMasterFacetLocalID(VALUE=val)
  CALL obj%GetSlaveFacetLocalID(VALUE=val)
  CALL obj%GetGlobalFacetID(VALUE=val)
  CALL OK(ALL(val .EQ. -1_I4B), "Get vector routines: value unchanged")

  val2 = -1
  CALL obj%GetMasterDimTag(isTranspose=math%no, VALUE=val2)
  CALL obj%GetSlaveDimTag(isTranspose=math%no, VALUE=val2)
  CALL OK(ALL(val2 .EQ. -1_I4B), "Get dim tag routines: value unchanged")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
