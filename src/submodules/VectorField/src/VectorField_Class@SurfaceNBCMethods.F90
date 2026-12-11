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

SUBMODULE(VectorField_Class) SurfaceNBCMethods
USE Display_Method, ONLY: ToString
USE ReallocateUtility, ONLY: Reallocate
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: TypeFEVariableVector
USE BaseType, ONLY: TypeFEVariableSpace
USE BaseType, ONLY: math => TypeMathOpt
USE FEVariable_Method, ONLY: NodalVariable
USE FEVariable_Method, ONLY: FEVariable_Set => Set
USE FEVariable_Method, ONLY: FEVariable_Deallocate => DEALLOCATE
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Deallocate => DEALLOCATE
USE ElemshapeData_Method, ONLY: ElemShapeData_Deallocate => DEALLOCATE
USE AbstractFE_Class, ONLY: AbstractFE_
USE ForceVector_Method, ONLY: ForceVector_
USE NeumannBC_Class, ONLY: NeumannBC_
USE AbstractMesh_Class, ONLY: AbstractMesh_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "VectorField_Class@SurfaceNBCMethods.F90"
#endif
CONTAINS

!----------------------------------------------------------------------------
!                                                       ApplySurfaceNeumannBC
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ApplySurfaceNeumannBC
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ApplySurfaceNeumannBC()"
#endif

CLASS(NeumannBC_), POINTER :: nbc
CLASS(AbstractMesh_), POINTER :: mesh
LOGICAL(LGT) :: isok
INTEGER(I4B) :: tbc, ibc, maxNNEGeo, maxNNE, spaceCompo(1)
INTEGER(I4B), ALLOCATABLE :: facetCon(:)
REAL(DFP), ALLOCATABLE :: xij(:, :), nbcValue(:, :), forceVec(:, :)
TYPE(FEVariable_) :: forceVar
TYPE(QuadraturePoint_) :: quad, facetQuad
TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd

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

maxNNEGeo = obj%geofedof%GetMaxTotalConnectivity()
maxNNE = obj%fedof%GetMaxTotalConnectivity()
spaceCompo = obj%GetSpaceCompo(1)

CALL Reallocate(xij, 3, maxNNEGeo)
CALL Reallocate(facetCon, maxNNE)
CALL Reallocate(forceVec, spaceCompo(1), maxNNE)
CALL Reallocate(nbcValue, spaceCompo(1), maxNNE)

forceVar = NodalVariable( &
           nrow=spaceCompo(1), ncol=maxNNE, rank=TypeFEVariableVector, &
           vartype=TypeFEVariableSpace)

mesh => obj%fedof%GetMeshPointer()

DO ibc = 1, tbc
  nbc => obj%GetNBCPointer(ibc)

  isok = ASSOCIATED(nbc)
  IF (.NOT. isok) CYCLE

  ! nbcField keeps only the data of this boundary condition, so that
  ! the other components and the other boundaries add nothing.
  CALL nbcField%SetAll(VALUE=math%zero)
  CALL nbcField%ApplyDirichletBC(dbc=nbc, times=times)

  CALL VectorFieldAssembleSurfaceSource( &
    obj=obj, nbc=nbc, fedof=obj%fedof, geofedof=obj%geofedof, &
    mesh=mesh, nbcField=nbcField, scale=scale, xij=xij, &
    forceVec=forceVec, nbcValue=nbcValue, forceVar=forceVar, quad=quad, &
    facetQuad=facetQuad, elemsd=elemsd, facetElemsd=facetElemsd, &
    geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
    facetCon=facetCon)
END DO

DEALLOCATE (xij, facetCon, forceVec, nbcValue)

CALL FEVariable_Deallocate(forceVar)
CALL QuadraturePoint_Deallocate(quad)
CALL QuadraturePoint_Deallocate(facetQuad)
CALL ElemShapeData_Deallocate(elemsd)
CALL ElemShapeData_Deallocate(geoElemsd)
CALL ElemShapeData_Deallocate(facetElemsd)
CALL ElemShapeData_Deallocate(geoFacetElemsd)

NULLIFY (nbc, mesh)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_ApplySurfaceNeumannBC

!----------------------------------------------------------------------------
!                        VectorFieldAssembleSurfaceSource@VectorFieldMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-05
! summary: Assemble surface source into RHS
!
!# Introduction
!
! This is an internal routine that assemble surface source (Neumann BC)
! into the right-hand side (RHS) vector of a scalar field.

SUBROUTINE VectorFieldAssembleSurfaceSource( &
  obj, nbc, fedof, geofedof, mesh, nbcField, scale, xij, forceVec, &
  nbcValue, forceVar, quad, facetQuad, elemsd, facetElemsd, geoElemsd, &
  geoFacetElemsd, facetCon)
  CLASS(VectorField_), INTENT(INOUT) :: obj
  CLASS(NeumannBC_), INTENT(INOUT) :: nbc
  CLASS(FEDOF_), INTENT(INOUT) :: fedof
  CLASS(FEDOF_), INTENT(INOUT) :: geofedof
  CLASS(AbstractMesh_), INTENT(INOUT) :: mesh
  CLASS(VectorField_), INTENT(INOUT) :: nbcField
  REAL(DFP), INTENT(IN) :: scale
  INTEGER(I4B), INTENT(INOUT) :: facetCon(:)
  !! Working arrays for connectivity
  !! geoCellCon: connectivity of the geometry
  !! geoFacetCon: connectivity of the geometry facet element
  !! cellCon: connectivity of the call
  REAL(DFP), INTENT(INOUT) :: xij(:, :), forceVec(:, :), nbcValue(:, :)
  !! Working arrays for element vectors and matrix
  TYPE(FEVariable_), INTENT(INOUT) :: forceVar
  !! Working variables
  TYPE(QuadraturePoint_), INTENT(INOUT) :: quad, facetQuad
  !! Working variables
  TYPE(ElemShapeData_), INTENT(INOUT) :: elemsd, facetElemsd, geoElemsd, &
                                         geoFacetElemsd
  !! Working variables for containing shape function data

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "VectorFieldAssembleSurfaceSource()"
#endif

  LOGICAL(LGT) :: isElemToEdge, isElemToFace, isok, isBroken
  INTEGER(I4B) :: tElemToFace, indx, localCellNumber, localFaceNumber, &
                  xij_i, xij_j, tFacetCon, nips, nrow, ncol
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
      nrow=nrow, ncol=ncol, islocal=math%yes, &
      storageFMT=TypeFieldOpt%storageFormatNodes)

    CALL FEVariable_Set( &
      obj=forceVar, val=nbcValue(1:nrow, 1:ncol), rank=TypeFEVariableVector, &
      vartype=TypeFEVariableSpace, scale=math%one, addContribution=math%no)

    IF (isBroken) THEN
      ! facetCon has all DOFs of the cell, so use the cell basis, but
      ! integrate over the facet
      nips = facetElemsd%nips
      elemsd%js(1:nips) = facetElemsd%js(1:nips)
      elemsd%ws(1:nips) = facetElemsd%ws(1:nips)
      CALL ForceVector_( &
        test=elemsd, c=forceVar, crank=TypeFEVariableVector, &
        ans=forceVec, nrow=nrow, ncol=ncol)
    ELSE
      CALL ForceVector_( &
        test=facetElemsd, c=forceVar, crank=TypeFEVariableVector, &
        ans=forceVec, nrow=nrow, ncol=ncol)
    END IF

    CALL obj%Set( &
      globalNode=facetCon(1:tFacetCon), VALUE=forceVec(1:nrow, 1:ncol), &
      scale=scale, addContribution=math%yes, islocal=math%yes, &
      storageFMT=TypeFieldOpt%storageFormatNodes)
  END DO

  NULLIFY (feptr, geofeptr)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE VectorFieldAssembleSurfaceSource

!----------------------------------------------------------------------------
!                                                             Include Errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SurfaceNBCMethods
