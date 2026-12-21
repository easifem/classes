! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

SUBMODULE(AssembleStiffnessMatrixUtility) VectorFieldMethods
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE ElemshapeData_Method, ONLY: GetInterpolation_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEVariable_Method, ONLY: QuadratureVariable
USE FieldOpt_Class, ONLY: TypeFieldOpt
USE ReallocateUtility, ONLY: Reallocate
USE StiffnessMatrix_Method, ONLY: StiffnessMatrix_
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                      "AssembleStiffnessMatrixUtility@VectorFieldMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                         VectorFieldAssembleStiffnessMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE VectorFieldAssembleStiffnessMatrix1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "VectorFieldAssembleStiffnessMatrix1()"
#endif

INTEGER(I4B) :: iel, tElements, maxNNE, maxNNEGeo, &
                tcellCon, ks_i, ks_j, xij_i, xij_j, &
                spaceCompo(1), maxQuadPoints
TYPE(QuadraturePoint_) :: quad
TYPE(ElemshapeData_) :: elemsd, geoelemsd
REAL(DFP), ALLOCATABLE :: xij(:, :), ks(:, :)
INTEGER(I4B), ALLOCATABLE :: cellcon(:)
TYPE(FEVariable_) :: lambdaVar, muVar, lambdaBar, muBar
CLASS(AbstractFE_), POINTER :: feptr, geofeptr
CLASS(AbstractMesh_), POINTER :: mesh
CLASS(FEDOF_), POINTER :: fedof, geofedof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

fedof => nodeField%fedof
mesh => fedof%GetMeshPointer()
geofedof => nodeField%geofedof
tElements = mesh%GetTotalElements()

IF (reset) CALL tanmat%set(VALUE=math%zero)


maxNNEGeo = geofedof%GetMaxTotalConnectivity()
CALL Reallocate(xij, 3, maxNNEGeo)

maxNNE = fedof%GetMaxTotalConnectivity()
CALL Reallocate(cellcon, maxNNE)

spaceCompo = nodeField%GetSpaceCompo(1)
CALL Reallocate(ks, spaceCompo(1) * maxNNE, spaceCompo(1) * maxNNE)

! the values of the fields, and the values at the quadrature points
maxQuadPoints = fedof%GetMaxTotalQuadraturePoints()
CALL lambdaField%InitiateFEVariable(fevar=lambdaVar)
CALL muField%InitiateFEVariable(fevar=muVar)
lambdaBar = QuadratureVariable(tsize=maxQuadPoints, &
                               varType=TypeFEVariableSpace, &
                               rank=TypeFEVariableScalar)
muBar = lambdaBar

DO iel = 1, tElements

  CALL fedof%SetFE(globalElement=iel, islocal=math%yes)
  feptr => fedof%GetFEPointer(globalElement=iel, islocal=math%yes)

  CALL geofedof%SetFE(globalElement=iel, islocal=math%yes)
  geofeptr => geofedof%GetFEPointer( &
              globalElement=iel, islocal=math%yes)

  CALL mesh%GetNodeCoord( &
    nodeCoord=xij, nrow=xij_i, ncol=xij_j, islocal=math%yes, &
    globalElement=iel)

  CALL fedof%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                              ans=cellcon, tsize=tcellCon, opt="A")

  CALL feptr%GetGlobalElemShapeData2( &
    geofeptr=geofeptr, elemsd=elemsd, geoelemsd=geoelemsd, xij=xij, &
    quad=quad)

#ifdef DEBUG_VER
  CALL AssertError2(spaceCompo(1), elemsd%nsd, myName, &
                    "a=space components of nodeField, b=space dimension")
#endif

  CALL GetCoefficient(meshField=lambdaField, iel=iel, elemsd=elemsd, &
                      geoelemsd=geoelemsd, fevar=lambdaVar, ans=lambdaBar)
  CALL GetCoefficient(meshField=muField, iel=iel, elemsd=elemsd, &
                      geoelemsd=geoelemsd, fevar=muVar, ans=muBar)

  ks = math%zero
  CALL StiffnessMatrix_( &
    test=elemsd, trial=elemsd, lambda=lambdaBar, mu=muBar, &
    islambdaYoungsModulus=islambdaYoungsModulus, &
    ans=ks, nrow=ks_i, ncol=ks_j)

  CALL tanmat%Set( &
    globalNode=cellcon(1:tcellCon), islocal=math%yes, &
    VALUE=ks(1:ks_i, 1:ks_j), storageFMT=TypeFieldOpt%storageFormatDOF, &
    scale=scale, addContribution=math%yes)
END DO

IF (ALLOCATED(xij)) DEALLOCATE (xij)
IF (ALLOCATED(ks)) DEALLOCATE (ks)
IF (ALLOCATED(cellcon)) DEALLOCATE (cellcon)
NULLIFY (feptr, geofeptr, mesh, fedof, geofedof)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE VectorFieldAssembleStiffnessMatrix1

!----------------------------------------------------------------------------
!                                                            GetCoefficient
!----------------------------------------------------------------------------

#include "../../include/AssembleMatrix/GetCoefficient.F90"

!----------------------------------------------------------------------------
!                                                          Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE VectorFieldMethods
