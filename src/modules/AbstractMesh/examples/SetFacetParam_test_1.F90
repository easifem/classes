!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the element type of a facet element of a mesh
!
! SetFacetParam sets the element type of a facet element. Initiate the
! facet elements first (InitiateFacetElements). GetFacetParam returns
! the element type.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with four
! Quadrangle4 elements (global numbers 13 to 16) and nine nodes:
!
!   3 ---- 6 ---- 4
!   |  14  |  16  |
!   7 ---- 9 ---- 8
!   |  13  |  15  |
!   1 ---- 5 ---- 2
!
! It has 12 facet elements: 4 internal and 8 on the domain boundary.
! Facet element 1 lies on the domain boundary.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: BOUNDARY_ELEMENT
  USE Elemdata_Class, ONLY: DOMAIN_BOUNDARY_ELEMENT
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE FEMesh_Class, ONLY: FEMesh_
  USE GlobalData, ONLY: I4B
  USE HDF5File_Class, ONLY: HDF5File_
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = &
    "./meshdata/very_small_quad4_mesh.h5"
  TYPE(FEMesh_) :: obj
  TYPE(HDF5File_) :: meshfile

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL meshfile%Initiate(filename=filename, mode="READ")
  CALL meshfile%OPEN()
  CALL obj%Initiate(hdf5=meshfile, DIM=2)
  CALL obj%InitiateFacetElements()

  ! Test 1: facet element 1 is a domain boundary facet
  BLOCK
    INTEGER(I4B) :: elemType
    CALL obj%GetFacetParam(facetElement=1_I4B, elementType=elemType)
    CALL OK(elemType .EQ. DOMAIN_BOUNDARY_ELEMENT, &
            "GetFacetParam: domain boundary")
    CALL OK(obj%IsDomainFacetElement(1_I4B), &
            "IsDomainFacetElement: before")
  END BLOCK

  ! Test 2: mark facet element 1 as a boundary facet
  BLOCK
    INTEGER(I4B) :: elemType
    CALL obj%SetFacetParam(facetElement=1_I4B, &
                           elementType=BOUNDARY_ELEMENT)
    CALL obj%GetFacetParam(facetElement=1_I4B, elementType=elemType)
    CALL OK(elemType .EQ. BOUNDARY_ELEMENT, "SetFacetParam: boundary")
    CALL OK(.NOT. obj%IsDomainFacetElement(1_I4B), &
            "IsDomainFacetElement: after")
  END BLOCK

  ! Test 3: the facet counts do not change
  BLOCK
    CALL OK(obj%GetTotalBoundaryFacetElements() .EQ. 8_I4B, &
            "GetTotalBoundaryFacetElements")
    CALL OK(obj%GetTotalInternalFacetElements() .EQ. 4_I4B, &
            "GetTotalInternalFacetElements")
  END BLOCK

  CALL obj%DEALLOCATE()
  CALL meshfile%DEALLOCATE()
END PROGRAM main
