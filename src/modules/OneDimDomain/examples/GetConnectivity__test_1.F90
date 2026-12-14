!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the connectivity of an element of a OneDimDomain
!
! GetConnectivity_ writes the two nodes of element iel, that is
! iel and iel + 1, into ans(1:2) and sets tsize = 2. The caller
! allocates ans with at least two entries.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimDomain_Class, ONLY: OneDimDomain_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimDomain_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(domain=[0.0_DFP, 1.0_DFP], totalElements=4)

! Test 1: first element
BLOCK
  INTEGER(I4B) :: ans(4), tsize
  ans = 0
  CALL obj%GetConnectivity_(globalElement=1, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 2, "GetConnectivity_: tsize")
  CALL OK(ALL(ans(1:2) .EQ. [1, 2]), "GetConnectivity_: element 1")
END BLOCK

! Test 2: last element, with islocal
BLOCK
  INTEGER(I4B) :: ans(2), tsize
  CALL obj%GetConnectivity_(globalElement=4, ans=ans, tsize=tsize, &
                            islocal=math%yes)
  CALL OK(ALL(ans(1:tsize) .EQ. [4, 5]), "GetConnectivity_: element 4")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
