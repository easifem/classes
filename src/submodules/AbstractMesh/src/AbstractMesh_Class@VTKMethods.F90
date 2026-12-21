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

SUBMODULE(AbstractMesh_Class) VTKMethods
USE ReallocateUtility, ONLY: Reallocate
USE InputUtility, ONLY: Input
USE ReferenceElement_Method, ONLY: GetVTKelementType_
USE GlobalData, ONLY: INT8
USE VTKFile_Class, ONLY: VTK_BINARY_APPENDED
USE VTKFile_Class, ONLY: VTK_UNSTRUCTUREDGRID
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "AbstractMesh_Class@VTKMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                ExportToVTK
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ExportToVTK
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_ExportToVTK()"
#endif

  LOGICAL(LGT) :: opentag_, closetag_, content_, isok, isNodeCoord
  INTEGER(INT8), ALLOCATABLE :: types(:)
  INTEGER(I4B) :: ncells, npoints, ii, jj, nne, maxnne, elemtype, tsize, &
    tElements, icell
  INTEGER(I4B), ALLOCATABLE :: vtkindx(:), connectivity(:), &
    offsets(:), cellcon(:), localcon(:)
  REAL(DFP), ALLOCATABLE :: xij(:, :)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

! main
  IF (.NOT. vtk%isInitiated) THEN

#ifdef DEBUG_VER
    isok = PRESENT(filename)
    CALL AssertError1(isok, myName, &
                      "VTKFile_ is not initiated, and filename is not " // &
                      "present.")
#endif

    CALL vtk%InitiateVTKFile(filename=filename, mode="NEW", &
                             DataFormat=VTK_BINARY_APPENDED, &
                             DataStructureType=VTK_UNSTRUCTUREDGRID)
  END IF

  ! the file contains only the active elements
  tElements = obj%GetTotalElements()
  ncells = 0
  DO ii = 1, tElements
    isok = obj%isElementActive(globalElement=ii, islocal=.TRUE.)
    IF (isok) ncells = ncells + 1
  END DO

  npoints = obj%GetTotalNodes()

  opentag_ = Input(DEFAULT=.TRUE., option=OpenTag)
  closetag_ = Input(DEFAULT=.TRUE., option=CloseTag)
  content_ = Input(DEFAULT=.TRUE., option=Content)

! Write piece information if OpenTag is true
  IF (opentag_) CALL vtk%WritePiece(npoints=npoints, ncells=ncells)

!  Write Points information
  isNodeCoord = PRESENT(nodeCoord)
  IF (isNodeCoord) THEN

#ifdef DEBUG_VER
    isok = (SIZE(nodecoord, 1) .EQ. 3) .AND. (SIZE(nodecoord, 2) .EQ. npoints)
    CALL AssertError1(isok, myName, &
                      "Shape of nodeCoord should be [3, nPoints]")
#endif

    CALL vtk%WritePoints(x=nodeCoord)

  ELSE

    CALL Reallocate(xij, 3, npoints)
    CALL obj%GetNodeCoord(nodecoord=xij, nrow=ii, ncol=jj)
    CALL vtk%WritePoints(x=xij)

  END IF

! Write Cells
  IF (content_) THEN

    maxnne = obj%GetMaxNNE()

#ifdef DEBUG_VER
    isok = maxnne .GT. 0
    CALL AssertError1(isok, myName, &
                      "maxnne should be greater than zero")
#endif

    ALLOCATE(types(ncells), offsets(0:ncells), &
             connectivity(maxnne * ncells), cellcon(maxnne), &
             localcon(maxnne), vtkindx(maxnne))

    offsets(0) = 0
    icell = 0

    cell_loop: DO ii = 1, tElements
      isok = obj%isElementActive(globalElement=ii, islocal=.TRUE.)
      IF (.NOT. isok) CYCLE cell_loop

      icell = icell + 1
      elemtype = obj%GetElemType(globalElement=ii, islocal=.TRUE.)

      CALL GetVTKelementType_(elemtype=elemtype, vtk_type=types(icell), &
                              nptrs=vtkindx, tsize=nne)

      offsets(icell) = offsets(icell - 1) + nne

      CALL obj%GetConnectivity_(globalElement=ii, islocal=.TRUE., &
                                ans=cellcon, tsize=tsize)

#ifdef DEBUG_VER
      isok = tsize .EQ. nne
      CALL AssertError1(isok, myName, &
                        "tsize should be equal to nne")
#endif

      CALL obj%GetLocalNodeNumber_(globalNode=cellcon(1:tsize), &
                                   ans=localcon(1:tsize), islocal=.FALSE.)

      DO jj = 1, nne
        connectivity(offsets(icell - 1) + jj) = localcon(vtkindx(jj)) - 1
      END DO

    END DO cell_loop

    tsize = offsets(ncells)

    CALL vtk%WriteCells(connectivity=connectivity(1:tsize), &
                        offsets=offsets(1:ncells), &
                        types=types(1:ncells))

  END IF

  IF (closetag_) THEN
    CALL vtk%WritePiece()
    CALL vtk%CLOSE()
  END IF

! clean up
  IF (ALLOCATED(types)) DEALLOCATE(types)
  IF (ALLOCATED(vtkindx)) DEALLOCATE(vtkindx)
  IF (ALLOCATED(connectivity)) DEALLOCATE(connectivity)
  IF (ALLOCATED(offsets)) DEALLOCATE(offsets)
  IF (ALLOCATED(cellcon)) DEALLOCATE(cellcon)
  IF (ALLOCATED(localcon)) DEALLOCATE(localcon)
  IF (ALLOCATED(xij)) DEALLOCATE(xij)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_ExportToVTK

!----------------------------------------------------------------------------
!                                                                 WriteData
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteData_vtk
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_WriteData_vtk()"
#endif

  TYPE(VTKFile_) :: vtk

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  CALL vtk%InitiateVTKFile(filename=filename, mode="NEW", &
                           DataFormat=VTK_BINARY_APPENDED, &
                           DataStructureType=VTK_UNSTRUCTUREDGRID)

  CALL obj%ExportToVTK(vtk=vtk)

  CALL vtk%DEALLOCATE()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_WriteData_vtk

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteData_vtk_r1
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_WriteData_vtk_r1()"
#endif

  TYPE(VTKFile_) :: vtk
  TYPE(String) :: location, action

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  CALL vtk%InitiateVTKFile(filename=filename, mode="NEW", &
                           DataFormat=VTK_BINARY_APPENDED, &
                           DataStructureType=VTK_UNSTRUCTUREDGRID)

  CALL obj%ExportToVTK(vtk=vtk, opentag=.TRUE., &
                       content=.TRUE., closetag=.FALSE.)
  location = String('node')
  action = String('open')
  CALL vtk%WriteDataArray(location=location, action=action)

  CALL vtk%WriteDataArray(NAME=dataName, x=DATA, &
                          numberOfComponents=1)

  action = String('close')
  CALL vtk%WriteDataArray(location=location, action=action)

  CALL vtk%WritePiece()
  CALL vtk%CLOSE()
  CALL vtk%DEALLOCATE()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_WriteData_vtk_r1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteData_vtk_r2
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_WriteData_vtk_r2()"
#endif

  TYPE(VTKFile_) :: vtk
  TYPE(String) :: location, action
  INTEGER(I4B) :: tdata, ii
  LOGICAL(LGT) :: isSingleData0

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  isSingleData0 = Input(DEFAULT=.FALSE., option=isSingleData)

  CALL vtk%InitiateVTKFile(filename=filename, mode="NEW", &
                           DataFormat=VTK_BINARY_APPENDED, &
                           DataStructureType=VTK_UNSTRUCTUREDGRID)

  CALL obj%ExportToVTK(vtk=vtk, opentag=.TRUE., &
                       content=.TRUE., closetag=.FALSE.)
  location = String('node')
  action = String('open')
  CALL vtk%WriteDataArray(location=location, action=action)

  tdata = SIZE(DATA, 1)

  IF (isSingleData0) THEN

    CALL vtk%WriteDataArray(NAME=dataNames(1), &
                            x=DATA(:, :), &
                            numberOfComponents=tdata)

  ELSE

    DO ii = 1, tdata
      CALL vtk%WriteDataArray(NAME=dataNames(ii), &
                              x=DATA(ii, :), &
                              numberOfComponents=1)
    END DO

  END IF

  action = String('close')
  CALL vtk%WriteDataArray(location=location, action=action)

  CALL vtk%WritePiece()
  CALL vtk%CLOSE()
  CALL vtk%DEALLOCATE()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_WriteData_vtk_r2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_WriteData_vtk_r3
#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "obj_WriteData_vtk_r3()"
#endif

  TYPE(VTKFile_) :: vtk
  TYPE(String) :: location, action
  INTEGER(I4B) :: tdata, ii, tcompo

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[START] ')
#endif

  tdata = SIZE(DATA, 1)
  tcompo = SIZE(DATA, 2)

  CALL vtk%InitiateVTKFile(filename=filename, mode="NEW", &
                           DataFormat=VTK_BINARY_APPENDED, &
                           DataStructureType=VTK_UNSTRUCTUREDGRID)

  CALL obj%ExportToVTK(vtk=vtk, opentag=.TRUE., &
                       content=.TRUE., closetag=.FALSE.)
  location = String('node')
  action = String('open')
  CALL vtk%WriteDataArray(location=location, action=action)

  DO ii = 1, tdata
    CALL vtk%WriteDataArray(NAME=dataNames(ii), &
                            x=DATA(ii, :, :), &
                            numberOfComponents=tcompo)
  END DO

  action = String('close')
  CALL vtk%WriteDataArray(location=location, action=action)

  CALL vtk%WritePiece()
  CALL vtk%CLOSE()
  CALL vtk%DEALLOCATE()

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName // '::' // myName // ' - ' // &
                          '[END] ')
#endif
END PROCEDURE obj_WriteData_vtk_r3

!----------------------------------------------------------------------------
!                                                             Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE VTKMethods
