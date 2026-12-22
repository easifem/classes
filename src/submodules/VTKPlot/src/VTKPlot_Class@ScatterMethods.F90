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

SUBMODULE(VTKPlot_Class) ScatterMethods
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: LGT
USE VTKFile_Class, ONLY: VTKFile_, VTK_BINARY, VTK_Polydata, VTK_ASCII
USE ZerosUtility, ONLY: Zeros
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                 Scatter3D
!----------------------------------------------------------------------------

MODULE PROCEDURE plot_scatter3D_1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "plot_scatter3D_1"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nPoints
TYPE(VTKFile_) :: vtk
REAL(DFP), ALLOCATABLE :: temp(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! check
#ifdef DEBUG_VER
isok = SIZE(x) .EQ. SIZE(y)
CALL AssertError1(isok, myName, &
                  'Size of x and y should be the same.')

isok = SIZE(y) .EQ. SIZE(z)
CALL AssertError1(isok, myName, &
                  'Size of y and z should be the same.')

isok = SIZE(x) .EQ. SIZE(z)
CALL AssertError1(isok, myName, &
                  'Size of x and z should be the same.')
#endif

nPoints = SIZE(x)

CALL vtk%InitiateVTKFile( &
  filename=filename, mode="NEW", DataFormat=VTK_ASCII, &
  DataStructureType=VTK_POLYDATA)

CALL vtk%WritePiece( &
  nPoints=nPoints, nVerts=nPoints, nLines=0_I4B, nStrips=0_I4B, &
  nPolys=0_I4B)

CALL vtk%WritePoints(x=x, y=y, z=z)

CALL vtk%WriteDataArray( &
  location=String("node"), action=String("open"))

temp = zeros(nPoints, 1.0_DFP)
CALL vtk%WriteDataArray( &
  name=String(TRIM(label)), x=temp, y=temp, z=z)

CALL vtk%WriteDataArray( &
  location=String("node"), action=String("close"))

CALL WritePointVerts(vtk=vtk, nPoints=nPoints)

CALL vtk%WritePiece()

CALL vtk%DEALLOCATE()

IF (ALLOCATED(temp)) DEALLOCATE (temp)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE plot_scatter3D_1

!----------------------------------------------------------------------------
!                                                                 Scatter3D
!----------------------------------------------------------------------------

MODULE PROCEDURE plot_scatter3D_2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "plot_scatter3D_2()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nPoints, ii, ndata
TYPE(VTKFile_) :: aVTKfile
TYPE(String) :: labelstr, node_str, open_str, close_str

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = SIZE(x) .EQ. SIZE(y)
CALL AssertError1(isok, myName, &
                  'Size of x and y should be the same.')

isok = SIZE(y) .EQ. SIZE(z, 1)
CALL AssertError1(isok, myName, &
                  'Size of y and z should be the same.')

isok = SIZE(x) .EQ. SIZE(z, 1)
CALL AssertError1(isok, myName, &
                  'Size of x and z should be the same.')
#endif

node_str = String("node")
open_str = String("open")
close_str = String("close")

nPoints = SIZE(x)
ndata = SIZE(z, 2)
CALL aVTKfile%InitiateVTKFile( &
  filename=filename, mode="NEW", dataFormat=VTK_BINARY, &
  dataStructureType=VTK_POLYDATA)

CALL aVTKfile%WritePiece( &
  nPoints=nPoints, nVerts=nPoints, nLines=0_I4B, nStrips=0_I4B, &
  nPolys=0_I4B)

CALL aVTKfile%WritePoints(x=x, y=y, z=z(:, 1))

CALL aVTKfile%WriteDataArray(location=node_str, action=open_str)

DO ii = 1, ndata
  labelstr = TRIM(label)//tostring(ii)
  CALL aVTKfile%WriteDataArray(name=labelstr, x=z(:, ii))
END DO

CALL aVTKfile%WriteDataArray(location=node_str, action=close_str)

CALL WritePointVerts(vtk=aVTKfile, nPoints=nPoints)

CALL aVTKfile%WritePiece()
CALL aVTKfile%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE plot_scatter3D_2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE plot_scatter3D_3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "plot_scatter3D_3()"
#endif
REAL(DFP) :: z(SIZE(x))

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

z = Zeros(SIZE(x), 1.0_DFP)
CALL obj%Scatter3D(x=x, y=y, z=z, label=label, filename=filename)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE plot_scatter3D_3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE plot_scatter3D_4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "plot_scatter3D_4()"
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: nPoints, ii, ndata
TYPE(VTKFile_) :: aVTKfile
TYPE(String) :: labelstr

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
isok = (SIZE(x) .EQ. SIZE(y)) .AND. (SIZE(y) .EQ. SIZE(z))
CALL AssertError1(isok, myName, &
                  'Size of x, y, and z should be the same.')
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF

isok = SIZE(w, 1) .EQ. SIZE(x)
CALL AssertError1(isok, myName, &
                  'Size of x, y, z, and size(w,1) should be the same.')
IF (.NOT. isok) THEN
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
  RETURN
END IF
#endif

nPoints = SIZE(x)
ndata = SIZE(w, 2)

CALL aVTKfile%InitiateVTKFile( &
  & filename=filename, &
  & mode="NEW", &
  & DataFormat=VTK_BINARY, &
  & DataStructureType=VTK_PolyData)

CALL aVTKfile%WritePiece(nPoints=nPoints, &
  & nVerts=nPoints, &
  & nLines=0_I4B, &
  & nStrips=0_I4B, &
  & nPolys=0_I4B)

CALL aVTKfile%WritePoints(x=x, y=y, z=z)

CALL aVTKfile%WriteDataArray(&
  & location=String("node"), &
  & action=String("open"))

DO ii = 1, ndata
  labelstr = TRIM(label)//tostring(ii)
  CALL aVTKfile%WriteDataArray(name=labelstr, x=w(:, ii))
END DO

CALL aVTKfile%WriteDataArray(&
  & location=String("node"), &
  & action=String("close"))

CALL WritePointVerts(vtk=aVTKfile, nPoints=nPoints)

CALL aVTKfile%WritePiece()
CALL aVTKfile%DEALLOCATE()

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE plot_scatter3D_4

!----------------------------------------------------------------------------
!                                                            WritePointVerts
!----------------------------------------------------------------------------

!> Write the Verts element with one vertex cell for each point, so that
! a viewer draws the points. Point `ii` is cell `ii`: connectivity is
! `0, 1, ..., nPoints - 1` and offsets is `1, 2, ..., nPoints`.
SUBROUTINE WritePointVerts(vtk, nPoints)
  TYPE(VTKFile_), INTENT(INOUT) :: vtk
  INTEGER(I4B), INTENT(IN) :: nPoints

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "WritePointVerts()"
#endif
  INTEGER(I4B), ALLOCATABLE :: offsets(:)
  INTEGER(I4B) :: ii

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[START] ')
#endif

  ALLOCATE (offsets(nPoints))
  DO ii = 1, nPoints
    offsets(ii) = ii
  END DO

  CALL vtk%WriteVerts(connectivity=offsets - 1, offsets=offsets)

  DEALLOCATE (offsets)

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
END SUBROUTINE WritePointVerts

!----------------------------------------------------------------------------
!                                                            Include errors
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE ScatterMethods
