!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the data of a facet element
!
! FacetData_SetParam sets the data of a facet: its element type and its
! master and slave cells with their local facet numbers.
! FacetData_GetParam returns them. FacetData_Iselement checks the
! element type of a facet; it is elemental. FacetData_Display_Filter
! prints a facet only if it has the given element type.
!
! The facet is the internal facet [5,9] of the mesh
! very_small_quad4_mesh.h5: local facet 2 of element 13 (master) and
! local facet 4 of element 15 (slave).

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: DOMAIN_BOUNDARY_ELEMENT
  USE Elemdata_Class, ONLY: INTERNAL_ELEMENT
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE FacetData_Class, ONLY: FacetData_
  USE FacetData_Class, ONLY: FacetData_Display_Filter
  USE FacetData_Class, ONLY: FacetData_GetParam
  USE FacetData_Class, ONLY: FacetData_Iselement
  USE FacetData_Class, ONLY: FacetData_SetParam
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(FacetData_) :: obj, objs(3)

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  ! Test 1: set all data, then get it back
  BLOCK
    INTEGER(I4B) :: elemType, master, slave, masterID, slaveID
    CALL FacetData_SetParam(obj=obj, elementType=INTERNAL_ELEMENT, &
                            masterCellNumber=13_I4B, &
                            slaveCellNumber=15_I4B, &
                            masterLocalFacetID=2_I4B, &
                            slaveLocalFacetID=4_I4B)
    CALL FacetData_GetParam(obj=obj, elementType=elemType, &
                            masterCellNumber=master, &
                            slaveCellNumber=slave, &
                            masterLocalFacetID=masterID, &
                            slaveLocalFacetID=slaveID)
    CALL OK(elemType .EQ. INTERNAL_ELEMENT, "GetParam: elementType")
    CALL OK(master .EQ. 13_I4B .AND. slave .EQ. 15_I4B, &
            "GetParam: cells")
    CALL OK(masterID .EQ. 2_I4B .AND. slaveID .EQ. 4_I4B, &
            "GetParam: local facets")
  END BLOCK

  ! Test 2: set one value, the others do not change
  BLOCK
    INTEGER(I4B) :: master, slave
    CALL FacetData_SetParam(obj=obj, slaveCellNumber=16_I4B)
    CALL FacetData_GetParam(obj=obj, masterCellNumber=master, &
                            slaveCellNumber=slave)
    CALL OK(master .EQ. 13_I4B .AND. slave .EQ. 16_I4B, &
            "SetParam: only slaveCellNumber")
  END BLOCK

  ! Test 3: check the element type, also on an array
  BLOCK
    LOGICAL(LGT) :: ans(3)
    CALL OK(FacetData_Iselement(obj, INTERNAL_ELEMENT), &
            "Iselement: internal")
    CALL OK(.NOT. FacetData_Iselement(obj, DOMAIN_BOUNDARY_ELEMENT), &
            "Iselement: not domain boundary")
    CALL FacetData_SetParam(obj=objs(1), elementType=INTERNAL_ELEMENT)
    CALL FacetData_SetParam(obj=objs(2), &
                            elementType=DOMAIN_BOUNDARY_ELEMENT)
    CALL FacetData_SetParam(obj=objs(3), elementType=INTERNAL_ELEMENT)
    ans = FacetData_Iselement(objs, DOMAIN_BOUNDARY_ELEMENT)
    CALL OK(ALL(ans .EQV. [.FALSE., .TRUE., .FALSE.]), &
            "Iselement: elemental")
  END BLOCK

  ! Test 4: print the facet only if it has the element type of the filter
  BLOCK
    CALL OK(CountLines(objs(1), DOMAIN_BOUNDARY_ELEMENT) .EQ. 0, &
            "Display_Filter: another type")
    CALL OK(CountLines(objs(1), INTERNAL_ELEMENT) .GT. 0, &
            "Display_Filter: internal")
    CALL OK(CountLines(objs(2), DOMAIN_BOUNDARY_ELEMENT) .GT. 0, &
            "Display_Filter: domain boundary")
  END BLOCK

CONTAINS

!----------------------------------------------------------------------------
!                                                                CountLines
!----------------------------------------------------------------------------

! Number of lines that FacetData_Display_Filter prints

FUNCTION CountLines(facet, filter) RESULT(ans)
  TYPE(FacetData_), INTENT(IN) :: facet
  !! facet to print
  INTEGER(I4B), INTENT(IN) :: filter
  !! element type
  INTEGER(I4B) :: ans
  !! number of lines

  INTEGER(I4B) :: unitno
  INTEGER :: ierr
  CHARACTER(256) :: errmsg

  OPEN (NEWUNIT=unitno, STATUS="scratch", ACTION="readwrite")
  CALL FacetData_Display_Filter(obj=facet, filter=filter, msg="facet", &
                                unitno=unitno)
  REWIND (unitno)
  ans = 0
  readloop: DO
    READ (unitno, *, IOSTAT=ierr, IOMSG=errmsg)
    IF (ierr .NE. 0) EXIT readloop
    ans = ans + 1
  END DO readloop
  CLOSE (unitno)
END FUNCTION CountLines

END PROGRAM main
