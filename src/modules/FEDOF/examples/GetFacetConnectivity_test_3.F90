!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing GetFacetConnectivity_ for H1 on hexahedra
!
! A facet of a Hexahedron8 element is a quadrangle with 4 vertices and
! 4 edges. For H1 hierarchical basis of order 2 the trace space on the
! facet has 4 vertex DOFs, 4 edge DOFs (one per edge) and 1 face DOF:
! 9 DOFs. All of them are DOFs of the element.
!
! The mesh small_hexa8_mesh.h5 has two Hexahedron8 elements.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/small_hexa8_mesh.h5"
INTEGER(I4B), PARAMETER :: order = 2, tfacets = 6, nfacet = 9
TYPE(FEDOF_) :: obj
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
INTEGER(I4B) :: found(64), con(64), nfound, ncon, iface, ii
LOGICAL(LGT) :: isSize, isSubset

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Hierarchical", &
                  order=order, dom=dom)

CALL obj%GetConnectivity_(ans=con, tsize=ncon, opt="All", &
                          globalElement=1, islocal=math%yes)

isSize = math%yes
isSubset = math%yes
DO iface = 1, tfacets
  CALL obj%GetFacetConnectivity_(ans=found, tsize=nfound, &
                                 globalElement=1, &
                                 localFaceNumber=iface, islocal=math%yes)
  isSize = isSize .AND. (nfound .EQ. nfacet)
  DO ii = 1, nfound
    isSubset = isSubset .AND. ANY(con(1:ncon) .EQ. found(ii))
  END DO
END DO

CALL OK(isSize, "facet: vertex, edge and face DOFs")
CALL OK(isSubset, "facet: DOFs belong to the element")

CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
