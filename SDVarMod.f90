    module SDVarMod
        use WaterShedMod
        USE WiuObservedMod
        integer :: CountyNum,StartYear,SDFunYear, forecastYear
        
          type SDVar_reachClass
              real :: percent
               integer :: CountyFID
               integer cells
            real,dimension(:), allocatable ::  WR_c,WR_s
            real,dimension(:), allocatable ::IRR_WU
            real,dimension(:), allocatable :: GVA_WU
            real,dimension(:), allocatable :: Pop_WU
            real,dimension(:), allocatable ::tol_WU
            real,dimension(:), allocatable :: deficit
        end type SDVar_reachClass
        
         type SDVarClass
             integer :: CountyFID
            !参数
            real :: b1
            real :: b2
            real :: b3
            real :: b4,b5
            real :: percent
            integer cells
            real area
            
            real :: excepted
            real :: range
            real ,dimension(:), allocatable ::  a1
            real ,dimension(:), allocatable ::  a2
            real,dimension(:), allocatable ::  a3
            real,dimension(:), allocatable ::  a4,a5
             real,dimension(:), allocatable ::  weight
             real,dimension(:), allocatable :: WR_CC
            real :: ww_wu
            !初始值
            real,dimension(:), allocatable ::  IRR_area
            real,dimension(:), allocatable ::  GVA
            real,dimension(:), allocatable ::  Pop
            real,dimension(:), allocatable ::IRR_WUI
            real,dimension(:), allocatable :: GVA_WUI
            real,dimension(:), allocatable :: Pop_WUI
            real,dimension(:), allocatable ::IRR_WU
            real,dimension(:), allocatable :: GVA_WU
            real,dimension(:), allocatable :: Pop_WU
            real,dimension(:), allocatable :: tol_WU
            real,dimension(:), allocatable :: tol_WW
            real,dimension(:), allocatable :: WR
            real,dimension(:), allocatable :: ww_wr
            
         end type SDVarClass
         
          type(SDVarClass), dimension(:), allocatable :: SDVar
            type(SDVar_reachClass), dimension(:), allocatable :: SDVar_reach
        
        contains
            subroutine InitSDVars(NSubCount)
                use ModConduct
                use InitWSPStateMod     
                
                implicit none
                integer CurRunoffGenType
                integer i,NSubCount
                
                if(allocated(SDVar))deallocate(SDVar)
                allocate(SDVar(CountyNum))
                 if(allocated(SDVar_reach))deallocate(SDVar_reach)
                allocate(SDVar_reach(NSubCount))
                  
                do i = 1,NSubCount
                    if(allocated(SDVar_reach(i).WR_s))deallocate(SDVar_reach(i).WR_s)
                    allocate(SDVar_reach(i).WR_s(SDFunYear + 1)) !万立方米
                    if(allocated(SDVar_reach(i).WR_c))deallocate(SDVar_reach(i).WR_c)
                    allocate(SDVar_reach(i).WR_c(SDFunYear + 1)) !万立方米
                    if(allocated(SDVar_reach(i).IRR_WU))deallocate(SDVar_reach(i).IRR_WU)
                    allocate(SDVar_reach(i).IRR_WU(SDFunYear + 1)) !万立方米
                    if(allocated(SDVar_reach(i).GVA_WU))deallocate(SDVar_reach(i).GVA_WU)
                    allocate(SDVar_reach(i).GVA_WU(SDFunYear + 1)) !万立方米
                    if(allocated(SDVar_reach(i).Pop_WU))deallocate(SDVar_reach(i).Pop_WU)
                    allocate(SDVar_reach(i).Pop_WU(SDFunYear + 1)) !万立方米
                    if(allocated(SDVar_reach(i).tol_WU))deallocate(SDVar_reach(i).tol_WU)
                    allocate(SDVar_reach(i).tol_WU(SDFunYear + 1)) !万立方米
                    if(allocated(SDVar_reach(i).deficit))deallocate(SDVar_reach(i).deficit)
                    allocate(SDVar_reach(i).deficit(SDFunYear + 1)) !万立方米
                     SDVar_reach(i).CountyFID = 0
                     SDVar_reach(i).percent = 0.0
                    SDVar_reach(i).WR_c = 0.0
                     SDVar_reach(i).WR_s = 0.0
                    SDVar_reach(i).IRR_WU = 0.0
                    SDVar_reach(i).GVA_WU = 0.0
                    SDVar_reach(i).Pop_WU = 0.0
                    SDVar_reach(i).tol_WU = 0.0
                     SDVar_reach(i).cells = 0
                     SDVar_reach(i).deficit = 0.0
                enddo
                
                do i = 1,CountyNum
                    if(allocated(SDVar(i).WR_CC))deallocate(SDVar(i).WR_CC)
                    allocate(SDVar(i).WR_CC(SDFunYear+1))
                     if(allocated(SDVar(i).weight))deallocate(SDVar(i).weight)
                    allocate(SDVar(i).weight(NSubCount))
                    
                    if(allocated(SDVar(i).IRR_area))deallocate(SDVar(i).IRR_area)
                    allocate(SDVar(i).IRR_area(SDFunYear + 1))   
                    if(allocated(SDVar(i).GVA))deallocate(SDVar(i).GVA)
                    allocate(SDVar(i).GVA(SDFunYear + 1))  
                    if(allocated(SDVar(i).Pop))deallocate(SDVar(i).Pop)
                    allocate(SDVar(i).Pop(SDFunYear + 1))  
                    
                    if(allocated(SDVar(i).IRR_WUI))deallocate(SDVar(i).IRR_WUI)
                    allocate(SDVar(i).IRR_WUI(SDFunYear + 1)) 
                    if(allocated(SDVar(i).GVA_WUI))deallocate(SDVar(i).GVA_WUI)
                    allocate(SDVar(i).GVA_WUI(SDFunYear + 1)) 
                    if(allocated(SDVar(i).Pop_WUI))deallocate(SDVar(i).Pop_WUI)
                    allocate(SDVar(i).Pop_WUI(SDFunYear + 1))  
                    
                    if(allocated(SDVar(i).IRR_WU))deallocate(SDVar(i).IRR_WU)
                    allocate(SDVar(i).IRR_WU(SDFunYear + 1)) 
                    if(allocated(SDVar(i).GVA_WU))deallocate(SDVar(i).GVA_WU)
                    allocate(SDVar(i).GVA_WU(SDFunYear + 1)) 
                    if(allocated(SDVar(i).Pop_WU))deallocate(SDVar(i).Pop_WU)
                    allocate(SDVar(i).Pop_WU(SDFunYear + 1)) 
                    
                    if(allocated(SDVar(i).tol_WU))deallocate(SDVar(i).tol_WU)
                    allocate(SDVar(i).tol_WU(SDFunYear + 1)) 
                    if(allocated(SDVar(i).tol_WW))deallocate(SDVar(i).tol_WW)
                    allocate(SDVar(i).tol_WW(SDFunYear + 1)) 
                    
                    if(allocated(SDVar(i).WR))deallocate(SDVar(i).WR)
                    allocate(SDVar(i).WR(SDFunYear + 1))  
                    if(allocated(SDVar(i).ww_wr))deallocate(SDVar(i).ww_wr)
                    allocate(SDVar(i).ww_wr(SDFunYear + 1))
                    
                    if(allocated(SDVar(i).a1))deallocate(SDVar(i).a1)
                    allocate(SDVar(i).a1(SDFunYear)) 
                    if(allocated(SDVar(i).a2))deallocate(SDVar(i).a2)
                    allocate(SDVar(i).a2(SDFunYear)) 
                    if(allocated(SDVar(i).a3))deallocate(SDVar(i).a3)
                    allocate(SDVar(i).a3(SDFunYear)) 
                    if(allocated(SDVar(i).a4))deallocate(SDVar(i).a4)
                    allocate(SDVar(i).a4(SDFunYear)) 
                     if(allocated(SDVar(i).a5))deallocate(SDVar(i).a5)
                    allocate(SDVar(i).a5(SDFunYear)) 
                    SDVar(i).CountyFID = 0
                    SDVar(i).b1 = 0.0
		            SDVar(i).b2 = 0.0
		            SDVar(i).b3 = 0.0
		            SDVar(i).b4 = 0.0
                     SDVar(i).b5 = 0.0
                    SDVar(i).excepted = 0.0
                    SDVar(i).range = 0.0

                    SDVar(i).ww_wu = 0.0
                    
                    SDVar(i).a1 = 0.0
		            SDVar(i).a2 = 0.0
		            SDVar(i).a3 = 0.0
		            SDVar(i).a4 = 0.0
                     SDVar(i).a5 = 0.0
		            SDVar(i).IRR_area = 0.0
                    SDVar(i).GVA = 0.0
		            SDVar(i).Pop = 0.0
                    SDVar(i).IRR_WUI = 0.0
		            SDVar(i).GVA_WUI = 0.0
                    SDVar(i).Pop_WUI = 0.0
                    SDVar(i).IRR_WU = 0.0
		            SDVar(i).GVA_WU = 0.0
                    SDVar(i).Pop_WU = 0.0
                    SDVar(i).tol_WU = 0.0
		            SDVar(i).tol_WW = 0.0
		            SDVar(i).WR = 0.0
                    SDVar(i).ww_wr = 0.0
                    
                    SDVar(i).weight = 0.0
                    
                     SDVar(i).percent = 0.0
                     SDVar(i).WR_CC = 0.0
                     
                     SDVar(i).cells = 0
                    SDVar(i).area = 0.0
                    
                enddo
                
              

            end subroutine
            
            subroutine ReadSD_EX(NSubCount)   
                use ModConduct
                use ParamRangeMod
                implicit none
                
                integer :: subid,i,j,pid,k,CountyFID,ReachID
                integer :: NSubCount,cell
                character(1000) :: filename,filename1,filename2,temp,CountyID,filename3,filename4,filename5
                logical ::  alive
                real :: irr_area,gva,pop,irr_wui,gva_wui,pop_wui,wr,area
                real :: b1,b2,b3,b4,b5,ww_wu,excepted,range,percent_c,percent_r,percent_db,percent_dx
            
               filename1 = trim(road)//"SD_Data\SDInit.txt" 
               filename2 = trim(road)//"SD_Data\SDParam.txt" 
               filename3 = trim(road)//"SD_Data\CountyPercent.txt" 
               filename4 = trim(road)//"SD_Data\ReachPercent.txt" 
               filename5 = trim(road)//"SD_Data\DBPercent.txt" 
                filename = trim(road)//"SD_Data\CountyWeight.txt" 
                open(10003,file = filename)   
               open(10001,file = filename1)
               open(10002,file = filename2)      
                 open(10004,file = filename3)  
                 open(10005,file = filename4)  
                 open(10011,file = filename5)  
                read (10001,*) temp
                read (10002,*) temp
                 read (10003,*) temp
                read (10004,*) temp
                read (10005,*) temp
                
                 do while (not(eof(10011)))  
                       
                        read(10011,*) subid, percent_db,percent_dx
                        IF (subid> WaterShed.NReach) then
                        else 
                            WiuSD(subid)%DB_P = percent_db
                            WiuSD(subid)%DX_P = percent_dx
                        endif
                        
                end do
                
                do i = 1,NSubCount
                    read (10005,*) ReachID,percent_r,CountyFID,cell
                    SDVar_reach(i).percent = percent_r
                    SDVar_reach(i).CountyFID = CountyFID
                     SDVar_reach(i).cells = cell
                enddo
                
                do i = 1,CountyNum
                    read (10001,*) CountyFID,irr_area,gva,pop,irr_wui,gva_wui,pop_wui,wr
                    read (10002,*) CountyFID,b1,b2,b3,b4,b5,ww_wu,excepted,range
                    read (10003,*) CountyFID,(SDVar(i).weight(j),j = 1,NSubCount)
                    read (10004,*) CountyFID,percent_c,cell,area
                    
                    SDVar(i).b1 = b1 
                    SDVar(i).b2 = b2
                    SDVar(i).b3 = b3
                    SDVar(i).b4 = b4
                    SDVar(i).b5 = b5
                    SDVar(i).excepted = excepted
                    SDVar(i).range = range
                    SDVar(i).ww_wu = ww_wu
                    SDVar(i).CountyFID = CountyFID
                    SDVar(i).IRR_area(1) = irr_area
                    SDVar(i).GVA(1) = gva
                    SDVar(i).Pop(1) = pop
                    SDVar(i).IRR_WUI(1) = irr_wui
                    SDVar(i).GVA_WUI(1) = gva_wui
                    SDVar(i).Pop_WUI(1) = pop_wui
                    SDVar(i).WR(1) = wr
                    SDVar(i).percent = percent_c
                    SDVar(i).cells = cell
                    SDVar(i).area = area
                enddo                     

                close(10001)
                close(10002)
                close(10003)
                close(10004)
                close(10005)
                close (10011)
            end subroutine
    
     
            
    end module