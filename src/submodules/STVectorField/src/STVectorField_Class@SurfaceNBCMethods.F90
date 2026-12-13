! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(STVectorField_Class) SurfaceNBCMethods
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: TypeFEVariableVector
USE BaseType, ONLY: TypeFEVariableSpaceTime
USE BaseType, ONLY: math => TypeMathOpt
USE ReallocateUtility, ONLY: Reallocate
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: FEVariable_Set => Set
USE FEVariable_Method, ONLY: FEVariable_Deallocate => DEALLOCATE
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Deallocate => DEALLOCATE
USE ElemshapeData_Method, ONLY: ElemShapeData_Deallocate => DEALLOCATE
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractOneDimFE_Class, ONLY: AbstractOneDimFE_
USE STForceVector_Method, ONLY: STForceVector_
USE NeumannBC_Class, ONLY: NeumannBC_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE SwapUtility, ONLY: Swap_

#ifdef DEBUG_VER
USE Display_Method, ONLY: Display
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Display => Display
USE ElemshapeData_Method, ONLY: ElemshapeData_Display => Display
#endif
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "STVectorField_Class@SurfaceNBCMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                       ApplySurfaceNeumannBC
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ApplySurfaceNeumannBC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ApplySurfaceNeumannBC()"
#endif

LOGICAL(LGT) :: isok

CLASS(NeumannBC_), POINTER :: nbc
CLASS(AbstractMesh_), POINTER :: mesh
CLASS(AbstractOneDimFE_), POINTER :: timefeptr

INTEGER(I4B) :: tbc, ibc, maxNNSGeo, maxNNS, maxNNT, spaceCompo(1)
INTEGER(I4B), ALLOCATABLE :: facetCon(:)
REAL(DFP), ALLOCATABLE :: xij(:, :), nbcValue(:, :, :), forceVec(:, :, :)

TYPE(FEVariable_) :: forceVar
TYPE(QuadraturePoint_) :: quad, facetQuad, timeQuad
TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd, &
                        timeelemsd, timegeoelemsd

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

tbc = obj%GetTotalNBC()
isok = tbc .GT. 0

IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

mesh => obj%fedof%GetMeshPointer()
CALL obj%timefedof%SetFE()
timefeptr => obj%timefedof%GetFEPointer()
CALL timefeptr%GetGlobalTimeElemShapeData( &
  elemsd=timeelemsd, geoelemsd=timegeoelemsd, quad=timeQuad, times=times)

maxNNSGeo = obj%geofedof%GetMaxTotalConnectivity()
maxNNS = obj%fedof%GetMaxTotalConnectivity()
maxNNT = obj%timefedof%GetMaxTotalConnectivity()
spaceCompo = obj%GetSpaceCompo(1)

CALL Reallocate(xij, 3, maxNNSGeo)
CALL Reallocate(facetCon, maxNNS)
CALL Reallocate(forceVec, spaceCompo(1), maxNNS, maxNNT)
CALL Reallocate(nbcValue, spaceCompo(1), maxNNT, maxNNS)  ! nodes FMT

! forceVar keeps the nodal values by space component, node and time
forceVar = NodalVariable( &
           dim1=spaceCompo(1), dim2=maxNNS, dim3=maxNNT, &
           rank=TypeFEVariableVector, &
           vartype=TypeFEVariableSpaceTime)

DO ibc = 1, tbc
  nbc => obj%GetNBCPointer(ibc)

  isok = ASSOCIATED(nbc)
  IF (.NOT. isok) CYCLE

  ! nbcField keeps only the data of this boundary condition, so that
  ! the other components and the other boundaries add nothing.
  CALL nbcField%SetAll(VALUE=math%zero)
  CALL nbcField%ApplyDirichletBC(dbc=nbc, times=times)

  CALL STVectorFieldAssembleSurfaceSource( &
    obj=obj, nbc=nbc, fedof=obj%fedof, geofedof=obj%geofedof, &
    mesh=mesh, nbcField=nbcField, scale=scale, xij=xij, &
    forceVec=forceVec, nbcValue=nbcValue, forceVar=forceVar, quad=quad, &
    facetQuad=facetQuad, elemsd=elemsd, facetElemsd=facetElemsd, &
    geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
    facetCon=facetCon, timeelemsd=timeelemsd)
END DO

DEALLOCATE (xij, nbcValue, forceVec, facetCon)
NULLIFY (timefeptr, mesh, nbc)
CALL FEVariable_Deallocate(forceVar)
CALL QuadraturePoint_Deallocate(quad)
CALL QuadraturePoint_Deallocate(facetQuad)
CALL QuadraturePoint_Deallocate(timeQuad)
CALL ElemshapeData_Deallocate(elemsd)
CALL ElemshapeData_Deallocate(facetElemsd)
CALL ElemshapeData_Deallocate(geoElemsd)
CALL ElemshapeData_Deallocate(geoFacetElemsd)
CALL ElemshapeData_Deallocate(timeelemsd)
CALL ElemshapeData_Deallocate(timegeoelemsd)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ApplySurfaceNeumannBC

!----------------------------------------------------------------------------
!                                          STVectorFieldAssembleSurfaceSource
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-12-11
! summary:  Assemble surface source
!
! This routine is internal to `obj_ApplySurfaceNeumannBC`. It adds the
! surface Neumann contribution of one condition `nbc` to `obj`.
!
! For each facet of the condition, it does these steps.
!
! 1. It reads the nodal values of `nbcField` on the facet.
! 2. It integrates them with the test functions over the facet.
! 3. It adds `scale` times the result to the nodes of the facet.
!
! The nodal values come ordered by space component, time component and
! node. The routine reorders them by space component, node and time
! component.
!
! In a broken space, the facet holds all DOFs of its cell. The routine
! then uses the cell shape functions with the facet quadrature weights.
! If the condition has no element-to-face data, nothing happens.
!
! Changes:
!   - 2026-11-03: reorder the nodal values by space component, node and
!     time component. Before, the space and time nodes had swapped
!     places.

SUBROUTINE STVectorFieldAssembleSurfaceSource( &
  obj, nbc, fedof, geofedof, mesh, nbcField, scale, xij, forceVec, &
  nbcValue, forceVar, quad, facetQuad, elemsd, facetElemsd, geoElemsd, &
  geoFacetElemsd, facetCon, timeelemsd)
  CLASS(STVectorField_), INTENT(INOUT) :: obj
  !! space-time vector field, it receives the result
  CLASS(NeumannBC_), INTENT(INOUT) :: nbc
  !! Neumann boundary condition to integrate
  CLASS(FEDOF_), INTENT(INOUT) :: fedof
  !! space degrees of freedom of the field
  CLASS(FEDOF_), INTENT(INOUT) :: geofedof
  !! degrees of freedom of the geometry
  CLASS(AbstractMesh_), INTENT(INOUT) :: mesh
  !! mesh of the field
  CLASS(STVectorField_), INTENT(INOUT) :: nbcField
  !! field that holds the boundary data of `nbc` on the domain
  REAL(DFP), INTENT(IN) :: scale
  !! scale for the Neumann boundary condition
  INTEGER(I4B), INTENT(INOUT) :: facetCon(:)
  !! work array for the connectivity of a facet
  REAL(DFP), INTENT(INOUT) :: xij(:, :), forceVec(:, :, :), nbcValue(:, :, :)
  !! work arrays: nodal coordinates, element vector, nodal values of
  !! `nbcField`.
  !! The order of `nbcValue` is space component, time component, node.
  TYPE(FEVariable_), INTENT(INOUT) :: forceVar
  !! work variable for the nodal values of the boundary data
  TYPE(QuadraturePoint_), INTENT(INOUT) :: quad, facetQuad
  !! work variables for the quadrature points of the cell and the facet
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd, geoElemsd, &
                                         geoFacetElemsd, timeelemsd
  !! shape function data of the cell, the facet, the geometry and the time
  !! element; the caller must fill `timeelemsd`

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "STVectorFieldAssembleSurfaceSource()"
#endif

  REAL(DFP) :: forceVec_swap(SIZE(forceVec, 1), SIZE(forceVec, 3), &
                             SIZE(forceVec, 2))
  REAL(DFP) :: nbcValue_swap(SIZE(nbcValue, 1), SIZE(nbcValue, 3), &
                             SIZE(nbcValue, 2))
  !! nodal values ordered by space component, node and time component.
  !! The interpolation of a nodal space-time vector FEVariable uses
  !! this order.
  LOGICAL(LGT) :: isElemToEdge, isElemToFace, isok, isBroken
  INTEGER(I4B) :: tElemToFace, indx, localCellNumber, localFaceNumber, &
                  forceVec_i, forceVec_j, forceVec_k, &
                  xij_i, xij_j, tFacetCon, nips, &
                  nbcValue_i, nbcValue_j, nbcValue_k
  CLASS(AbstractFE_), POINTER :: feptr, geofeptr

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  isElemToEdge = nbc%IsElemToEdgeInitiated()
  isElemToFace = nbc%IsElemToFaceInitiated()

  isok = isElemToEdge .OR. isElemToFace
  IF (.NOT. isok) THEN

#ifdef DEBUG_VER
    CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                      'isElemToEdge and isElemToFace are both .false. '// &
                      " So, nothing to do.")
#endif

#ifdef DEBUG_VER
    CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                            '[END] ')
#endif

    RETURN
  END IF

  tElemToFace = nbc%GetTotalElemToFace()
  isBroken = fedof%GetIsBrokenSpace()

  DO indx = 1, tElemToFace
    CALL nbc%GetElemToFace(indx=indx, localCellNumber=localCellNumber, &
                           localFaceNumber=localFaceNumber)

    CALL fedof%SetFE(globalElement=localCellNumber, islocal=math%yes)
    feptr => fedof%GetFEPointer(globalElement=localCellNumber, &
                                islocal=math%yes)

    CALL geofedof%SetFE(globalElement=localCellNumber, islocal=math%yes)
    geofeptr => geofedof%GetFEPointer(globalElement=localCellNumber, &
                                      islocal=math%yes)

    CALL fedof%GetFacetConnectivity_( &
      globalElement=localCellNumber, islocal=math%yes, ans=facetCon, &
      tsize=tFacetCon, localFaceNumber=localFaceNumber)

    CALL mesh%GetNodeCoord( &
      nodeCoord=xij, nrow=xij_i, ncol=xij_j, islocal=math%yes, &
      globalElement=localCellNumber)

    CALL feptr%GetGlobalFacetElemShapeData2( &
      geofeptr=geofeptr, elemsd=elemsd, facetElemsd=facetElemsd, &
      geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
      localFaceNumber=localFaceNumber, quad=quad, facetQuad=facetQuad, &
      xij=xij)

    CALL nbcField%Get( &
      VALUE=nbcValue, globalNode=facetCon(1:tFacetCon), &
      dim1=nbcValue_i, dim2=nbcValue_j, dim3=nbcValue_k, &
      islocal=math%yes, storageFMT=TypeFieldOpt%storageFormatNodes)

    ! swap the node and time axes
    CALL Swap_(a=nbcValue_swap, b=nbcValue, i1=1, i2=3, i3=2)

    CALL FEVariable_Set( &
      obj=forceVar, &
      val=nbcValue_swap(1:nbcValue_i, 1:nbcValue_k, 1:nbcValue_j), &
      rank=TypeFEVariableVector, vartype=TypeFEVariableSpaceTime, &
      scale=math%one, addContribution=math%no)

    IF (isBroken) THEN
      ! facetCon has all DOFs of the cell, so use the cell basis, but
      ! integrate over the facet
      nips = facetElemsd%nips
      elemsd%js(1:nips) = facetElemsd%js(1:nips)
      elemsd%ws(1:nips) = facetElemsd%ws(1:nips)
      CALL STForceVector_( &
        testSpace=elemsd, testTime=timeelemsd, c=forceVar, &
        crank=TypeFEVariableVector, ans=forceVec, &
        dim1=forceVec_i, dim2=forceVec_j, dim3=forceVec_k)
    ELSE
      CALL STForceVector_( &
        testSpace=facetElemsd, testTime=timeelemsd, c=forceVar, &
        crank=TypeFEVariableVector, ans=forceVec, &
        dim1=forceVec_i, dim2=forceVec_j, dim3=forceVec_k)
    END IF

    CALL Swap_(a=forceVec_swap, b=forceVec, i1=1, i2=3, i3=2)

    CALL obj%Set( &
      globalNode=facetCon(1:tFacetCon), &
      VALUE=forceVec_swap(1:forceVec_i, 1:forceVec_k, 1:forceVec_j), &
      scale=scale, addContribution=math%yes, islocal=math%yes)

  END DO

  NULLIFY (feptr, geofeptr)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE STVectorFieldAssembleSurfaceSource

!----------------------------------------------------------------------------
!                                                             Include Errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SurfaceNBCMethods
