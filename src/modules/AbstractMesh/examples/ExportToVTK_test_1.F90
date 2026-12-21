!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Export a mesh with an inactive element to a VTK file
!
! ExportToVTK and WriteData write only the active elements. The number
! of cells, the connectivity, the offsets and the cell types must all
! skip an inactive element.
!
! The mesh three_quads_three_surfaces.msh.txt is a row of three
! Quadrangle4 elements:
!
!   8 ----- 7 ----- 6 ----- 5
!   |  19   |  21   |  20   |
!   1 ----- 2 ----- 3 ----- 4
!
! Element 20 is the second element of the mesh. Without it the file has
! the cells 19 and 21. Nodes start at 0 in the file, so
!
!   connectivity = [0, 1, 6, 7, 1, 2, 5, 6]
!   offsets = [4, 8]
!   types = [9, 9] (VTK_QUAD)
!
! The file stores each array in base64, with its size in bytes (4 byte
! integer) in front. The test searches the file for these texts.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElemData_Class, ONLY: Elemdata_
USE ElemData_Class, ONLY: Elemdata_Set
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MSHFile_Class, ONLY: MSHFile_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE VTKFile_Class, ONLY: VTKFile_

IMPLICIT NONE

CHARACTER(*), PARAMETER :: h5Name = "ExportToVTK_test_1.h5"
CHARACTER(*), PARAMETER :: vtuName = "ExportToVTK_test_1.vtu"
CHARACTER(*), PARAMETER :: connectivity = &
  "IAAAAAAAAAABAAAABgAAAAcAAAABAAAAAgAAAAUAAAAGAAAA"
CHARACTER(*), PARAMETER :: offsets = "CAAAAAQAAAAIAAAA"
CHARACTER(*), PARAMETER :: types = "AgAAAAkJ"
TYPE(FEMesh_) :: obj
TYPE(HDF5File_) :: meshfile
TYPE(VTKFile_) :: vtk
TYPE(Elemdata_), POINTER :: elemptr
REAL(DFP) :: r1(8), r2(2, 8), r3(1, 3, 8)

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL MakeFile("./meshdata/three_quads_three_surfaces.msh.txt", h5Name, &
              meshfile)
CALL obj%Initiate(hdf5=meshfile, DIM=2_I4B)
CALL meshfile%DEALLOCATE()
CALL DeleteFile(h5Name)

! all elements are active
CALL obj%WriteData(filename=vtuName)
CALL OK(HasText(vtuName, 'NumberOfCells="3"'), "all active: three cells")
CALL DeleteFile(vtuName)

elemptr => obj%GetElemDataPointer(globalElement=20_I4B)
CALL Elemdata_Set(obj=elemptr, isActive=math%no)
elemptr => NULL()

! Test 1: ExportToVTK
CALL obj%ExportToVTK(vtk=vtk, filename=vtuName)
CALL vtk%DEALLOCATE()
CALL CheckFile("ExportToVTK")

! Test 2: the forms of WriteData
CALL obj%WriteData(filename=vtuName)
CALL CheckFile("WriteData")

r1 = 1.0_DFP
CALL obj%WriteData(filename=vtuName, DATA=r1, dataName=String("u"))
CALL CheckFile("WriteData, scalar")

r2 = 1.0_DFP
CALL obj%WriteData(filename=vtuName, DATA=r2, &
                   dataNames=[String("u"), String("v")])
CALL CheckFile("WriteData, scalars")

r3 = 1.0_DFP
CALL obj%WriteData(filename=vtuName, DATA=r3, dataNames=[String("w")])
CALL CheckFile("WriteData, vector")

CALL obj%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                 CheckFile
!----------------------------------------------------------------------------

! Check the cells of the VTK file and delete the file.

SUBROUTINE CheckFile(msg)
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the case

  CALL OK(HasText(vtuName, 'NumberOfCells="2"'), msg//": two cells")
  CALL OK(HasText(vtuName, connectivity), msg//": connectivity")
  CALL OK(HasText(vtuName, offsets), msg//": offsets")
  CALL OK(HasText(vtuName, types), msg//": types")
  CALL DeleteFile(vtuName)
END SUBROUTINE CheckFile

!----------------------------------------------------------------------------
!                                                                   HasText
!----------------------------------------------------------------------------

FUNCTION HasText(filename, text) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filename
  !! file to search
  CHARACTER(*), INTENT(IN) :: text
  !! text to find
  LOGICAL :: ans
  !! true if the file contains the text

  INTEGER :: unitno, fsize
  CHARACTER(:), ALLOCATABLE :: buffer

  OPEN (NEWUNIT=unitno, FILE=filename, STATUS="old", ACTION="read", &
        ACCESS="stream", FORM="unformatted")
  INQUIRE (UNIT=unitno, SIZE=fsize)
  ALLOCATE (CHARACTER(fsize) :: buffer)
  READ (unitno) buffer
  CLOSE (unitno)
  ans = INDEX(buffer, text) .GT. 0
END FUNCTION HasText

!----------------------------------------------------------------------------
!                                                                  MakeFile
!----------------------------------------------------------------------------

! Read a Gmsh text mesh and write it to an HDF5 file, left open.

SUBROUTINE MakeFile(mshName, h5Name, meshfile)
  CHARACTER(*), INTENT(IN) :: mshName
  !! Gmsh mesh file to read
  CHARACTER(*), INTENT(IN) :: h5Name
  !! HDF5 file to write
  TYPE(HDF5File_), INTENT(INOUT) :: meshfile
  !! HDF5 mesh file

  TYPE(MSHFile_) :: source

  CALL source%Initiate(filename=mshName, STATUS="OLD", ACTION="READ")
  CALL source%OPEN()
  CALL source%READ()
  CALL meshfile%Initiate(filename=h5Name, mode="NEW")
  CALL meshfile%SetOverwriteStat(math%yes)
  CALL meshfile%OPEN()
  CALL source%Export(hdf5=meshfile, group="")
  CALL source%DEALLOCATE()
END SUBROUTINE MakeFile

!----------------------------------------------------------------------------
!                                                                DeleteFile
!----------------------------------------------------------------------------

SUBROUTINE DeleteFile(filename)
  CHARACTER(*), INTENT(IN) :: filename
  !! file to delete

  INTEGER :: unitno

  OPEN (NEWUNIT=unitno, FILE=filename, STATUS="old", ACTION="read")
  CLOSE (unitno, STATUS="delete")
END SUBROUTINE DeleteFile

END PROGRAM main
