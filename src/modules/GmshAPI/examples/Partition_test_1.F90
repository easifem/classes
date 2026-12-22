!> author: Shion Shimizu
! date: 2026-12-22
! summary: Partition the mesh of a rectangle into two parts
!
! The test meshes the rectangle [0, 2] x [0, 1] (OpenCASCADE kernel,
! mesh size 0.2) and partitions the mesh into two parts. Gmsh chooses the
! partition of each element. Afterwards the model has two partitions.
! Unpartition removes them again.
!
! The gmsh 5.0 C function gmshModelMeshPartition has the element tags and
! the partitions as arguments (#1933).
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Gmsh_Class, ONLY: Gmsh_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(Gmsh_) :: gmsh
INTEGER(I4B) :: ierr, tag

CALL e%SetQuietMode(math%yes)

ierr = gmsh%Initialize()
ierr = gmsh%option%SetNumber(name="General.Terminal", VALUE=0)
ierr = gmsh%option%SetNumber(name="Mesh.MeshSizeMax", VALUE=0.2_DFP)
ierr = gmsh%model%Add("Partition_test")

tag = gmsh%model%occ%AddRectangle(x=0.0_DFP, y=0.0_DFP, z=0.0_DFP, &
                                  dx=2.0_DFP, dy=1.0_DFP, &
                                  roundedRadius=0.0_DFP)
ierr = gmsh%model%occ%Synchronize()
ierr = gmsh%model%mesh%Generate(dim=2)

! Test 1: two partitions
ierr = gmsh%model%mesh%Partition(numPart=2)
CALL OK(ierr .EQ. 0, "Partition: no error")
CALL OK(gmsh%model%GetNumberOfPartitions() .EQ. 2, "Partition: two parts")

! Test 2: Unpartition removes the partitions
ierr = gmsh%model%mesh%Unpartition()
CALL OK(gmsh%model%GetNumberOfPartitions() .EQ. 0, "Unpartition: no parts")

ierr = gmsh%Finalize()
END PROGRAM main
