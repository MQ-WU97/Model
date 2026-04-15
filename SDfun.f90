module SDfun

   USE WiuObservedMod
    use ModConduct
contains
    
     subroutine SDModel(nowYear,NSubCount)
         use SDVarMod
         integer nowYear,j,NSubCount
         integer :: temp1
         real :: TotalWu, DomeWu, IrrWu, IndWu, TotalWW, temp2,temp
         
         xc1 = 2000.83118
         c1 = 4.006049
         s1 = -0.71764
         y1 = 30.801048
         !e1 = 2.7182818
         xc2 = 1999.25697
         c2 = 10.63017
         s2 = 3.56034
         y2 = 23.59649
         
        xc2 = 1999.25697
         c2 = 10.63017
         s2 = 3.56034
         y2 = 23.59649
         
        
         
         yearindex = nowYear - StartYear + 1
         do i = 1,CountyNum 
             
             iF (yearindex>1) then
                 if(SDVar(i).ww_wr(yearindex - 1) < SDVar(i).excepted) then
                     SDVar(i).a1(yearindex - 1) = 2 - exp( SDVar(i).b1 * (SDVar(i).ww_wr(yearindex-1) - SDVar(i).excepted) / SDVar(i).range)
                     SDVar(i).a2(yearindex - 1) = 2 - exp( SDVar(i).b2 * (SDVar(i).ww_wr(yearindex-1) - SDVar(i).excepted) / SDVar(i).range)
                     SDVar(i).a3(yearindex - 1) = 2 - exp( SDVar(i).b3 * (SDVar(i).ww_wr(yearindex-1) - SDVar(i).excepted) / SDVar(i).range)
                     SDVar(i).a4(yearindex - 1) = 2 - exp( SDVar(i).b4 * (SDVar(i).ww_wr(yearindex-1) - SDVar(i).excepted) / SDVar(i).range)
                     SDVar(i).a5(yearindex - 1) =( 2 - exp( SDVar(i).b5 * (SDVar(i).ww_wr(yearindex-1) - SDVar(i).excepted) / SDVar(i).range) )* 0.2 + 0.8
                 else
                     SDVar(i).a1(yearindex - 1) = exp(-1 * SDVar(i).b1 * (SDVar(i).ww_wr(yearindex-1) - SDVar(i).excepted) / SDVar(i).range)
                     SDVar(i).a2(yearindex - 1) = exp(-1 * SDVar(i).b2 * (SDVar(i).ww_wr(yearindex-1) - SDVar(i).excepted) / SDVar(i).range)
                     SDVar(i).a3(yearindex - 1) = exp(-1 * SDVar(i).b3 * (SDVar(i).ww_wr(yearindex-1) - SDVar(i).excepted) / SDVar(i).range)
                     SDVar(i).a4(yearindex - 1) = exp(-1 * SDVar(i).b4 * (SDVar(i).ww_wr(yearindex-1) - SDVar(i).excepted) / SDVar(i).range)
                     SDVar(i).a5(yearindex - 1) = exp(-1 * SDVar(i).b5 * (SDVar(i).ww_wr(yearindex-1) - SDVar(i).excepted) / SDVar(i).range) * 0.2 + 0.8
                 endif
                 
                   SDVar(i).a1(yearindex - 1) = 1
                     SDVar(i).a2(yearindex - 1) = 1
                     SDVar(i).a3(yearindex - 1) = 1
                     SDVar(i).a4(yearindex - 1) = 1
                     SDVar(i).a5(yearindex - 1) = 1
                 
                    SDVar(i).ww_wu = SDVar(i).a5(yearindex - 1) 
                 
                    SDVar(i).Pop(yearindex) =  SDVar(i).Pop(yearindex-1) + (PopCalculate(nowYear,i)  -  PopCalculate(nowYear - 1,i)) *   SDVar(i).a3(yearindex - 1)
                    SDVar(i).GVA(yearindex) = SDVar(i).GVA(yearindex - 1) +  GvaCalculate(nowYear,i)  * SDVar(i).a2(yearindex - 1) 
                    SDVar(i).IRR_area(yearindex) =  SDVar(i).IRR_area(yearindex - 1) + SDVar(i).IRR_area(yearindex - 1) * 0.007 * SDVar(i).a2(yearindex - 1)
                    SDVar(i).IRR_WUI(yearindex) =  SDVar(i).IRR_WUI(yearindex - 1) - 0.01 * SDVar(i).IRR_WUI(yearindex - 1) * SDVar(i).a4(yearindex - 1)
                    SDVar(i).Pop_WUI(yearindex) = SDVar(i).Pop_WUI(yearindex - 1)  + PopICalculate(nowYear,i)
                    SDVar(i).GVA_WUI(yearindex) =  GvaICalculate(nowYear,i)
                    SDVar(i).Pop_WU(yearindex) =SDVar(i).Pop(yearindex) * SDVar(i).Pop_WUI(yearindex)
                    SDVar(i).IRR_WU(yearindex) =SDVar(i).IRR_area(yearindex) * SDVar(i).IRR_WUI(yearindex)
                    SDVar(i).GVA_WU(yearindex) =SDVar(i).GVA(yearindex) * SDVar(i).GVA_WUI(yearindex)
                    SDVar(i).tol_WU(yearindex) = SDVar(i).GVA_WU(yearindex) + SDVar(i).IRR_WU(yearindex) + SDVar(i).Pop_WU(yearindex)
                    SDVar(i).tol_WW(yearindex)= SDVar(i).tol_WU(yearindex) * SDVar(i).ww_wu
                    !反馈后
                    SDVar(i).GVA(yearindex) = SDVar(i).GVA(yearindex) * SDVar(i).ww_wu 
                    SDVar(i).Pop_WUI(yearindex) = SDVar(i).Pop_WUI(yearindex) * SDVar(i).ww_wu 
                    SDVar(i).IRR_WUI(yearindex) = SDVar(i).IRR_WUI(yearindex) * SDVar(i).ww_wu !totolWW = SDVar(i).tol_WW(yearindex)
                    SDVar(i).GVA_WUI(yearindex) =  GvaICalculate(nowYear,i)
                    SDVar(i).Pop_WU(yearindex) =SDVar(i).Pop_WU(yearindex) * SDVar(i).ww_wu
                    SDVar(i).IRR_WU(yearindex) =SDVar(i).IRR_WU(yearindex) * SDVar(i).ww_wu
                    SDVar(i).GVA_WU(yearindex) =SDVar(i).GVA_WU(yearindex) * SDVar(i).ww_wu
                    !SDVar(i).WR(yearindex) = SDVar(i).WR(yearindex) - SDVar(i).tol_WW(yearindex - 1) 
                    SDVar(i).WW_WR(yearindex) = SDVar(i).tol_WW(yearindex) /  SDVar(i).WR(yearindex)  

                    if (SDVar(i).WR(yearindex) <=0) then
                        temp = 0.01
                        SDVar(i).WW_WR(yearindex) = SDVar(i).tol_WW(yearindex) /  temp
                    endif

             else

                    SDVar(i).Pop_WU(1) =SDVar(i).Pop(1) * SDVar(i).Pop_WUI(1)
                    SDVar(i).IRR_WU(1) =SDVar(i).IRR_area(1) * SDVar(i).IRR_WUI(1)
                    SDVar(i).GVA_WU(1) =SDVar(i).GVA(1) * SDVar(i).GVA_WUI(1)
                    SDVar(i).tol_WU(1) = SDVar(i).GVA_WU(1) + SDVar(i).IRR_WU(1) + SDVar(i).Pop_WU(1)
                    SDVar(i).tol_WW(1)= SDVar(i).tol_WU(1)* SDVar(i).ww_wu   
                    SDVar(i).WW_WR(1) = SDVar(i).tol_WW(1) /  SDVar(i).WR(1)   !年末状态
                    !totolWW = SDVar(i).tol_WW(1)
             endif     
         enddo
         

         iF (yearindex>=1) then
             do i = 1,NSubCount
                  
                
                temp1 = SDVar_reach(i).CountyFID + 1
                !temp2 = SDVar_reach(i).percent
                temp2 = SDVar(temp1).weight(i)
                SDVar_reach(i).tol_WU(yearindex) = SDVar(temp1).tol_WW(yearindex) * temp2 
                SDVar_reach(i).IRR_WU(yearindex) = SDVar(temp1).IRR_WU(yearindex) * temp2  * SDVar(temp1).ww_wu  
                SDVar_reach(i).GVA_WU(yearindex) = SDVar(temp1).GVA_WU(yearindex) * temp2  * SDVar(temp1).ww_wu  
                SDVar_reach(i).Pop_WU(yearindex) = SDVar(temp1).Pop_WU(yearindex) * temp2  * SDVar(temp1).ww_wu  
                WiuSD(i)%DAY_W = SDVar_reach(i).tol_WU(yearindex) / 365 * 10000
                WiuSD(i)%DBC = WiuSD(i)%DAY_W * WiuSD(i)%DB_P
                WiuSD(i)%DXC = WiuSD(i)%DAY_W * WiuSD(i)%DX_P
                WiuSD(i)%NYC = SDVar_reach(i).IRR_WU(yearindex) / 365 * 10000
                WiuSD(i)%SHC = SDVar_reach(i).Pop_WU(yearindex) / 365 * 10000
                WiuSD(i)%GYC = SDVar_reach(i).GVA_WU(yearindex) / 365 * 10000
                WiuSD(i)%QTC = 0
                
                ! WiuSD(i)%DAY_W = 0
                ! WiuSD(i)%DBC = 0
                !WiuSD(i)%DXC = 0
                !WiuSD(i)%NYC = 0
                !WiuSD(i)%SHC = 0
                !WiuSD(i)%GYC = 0
                !WiuSD(i)%QTC = 0
                
                !write(10009,'(2I,7F15.3)') i, nowYear, WiuSD(i)%DAY_W ,WiuSD(i)%DBC ,WiuSD(i)%DXC,WiuSD(i)%NYC , WiuSD(i)%SHC, WiuSD(i)%GYC ,SDVar_reach(i).deficit(yearindex) 
                
                
            enddo
         endif
         
         
     end subroutine
     
         
    subroutine WR_Change(NSubCount,s,y)  
     use SDVarMod
        implicit none
        integer ::  NSubCount
        integer :: j,i,s,y
        real :: temp,TEMP2
        
        temp = 0
        !y = forecastYear - StartYear（1）  从1开始
        
        do   i = 1,NSubCount
            
            !temp =  temp + SDVar_reach(i).WR_c(y) / SDVar_reach(i).cells  * SDVar(s).weight(i)
            if(y ==1) then
                TEMP2 = 0
            else 
                TEMP2 = SDVar_reach(i).WR_s(y + 1) -  SDVar_reach(i).WR_s(y)  !用状态量相减作为
                !TEMP2 = SDVar_reach(i).WR_c(y)  !
            endif
            
            temp =  temp + TEMP2 / SDVar_reach(i).cells  * SDVar(s).weight(i)
        enddo
            
         !SDVar(s).WR_CC(y) = temp /  SDVar(s).percent
         if(y==1) then
              SDVar(s).WR_CC(y) = 2500
         else
            SDVar(s).WR_CC(y)  = temp * SDVar(s).cells
         endif
         
    
        !
        ! do   i = 1,NSubCount
        !    temp =  temp + SDVar_reach(i).WR_c(y) * SDVar(s).weight(i)
        !enddo
        !SDVar(s).WR_CC(y)  = temp 
        
    end subroutine  
    
     function GvaICalculate(year,i)result(GVAWUI)
        implicit none
        integer,intent(in) :: year,i
        real:: GVAWUI, z,s,xc,c,y
        select case (i)
        case(1)     
            GVAWUI = 0.003
               !GVAWUI = 0.12668/(1+(0.0003913/(year-1967+1))**0.00856)/(1+((year-1967+1)/17.37707)**4.29035)   !61
        case(2)
            GVAWUI = 0.007
               !GVAWUI = 0.16022/(1+(0.23155/(year-1967+1))**0.34219)/(1+((year-1967+1)/16.568552)**3.19714)  !62
            case(3)
               GVAWUI = 0.002  !64
            end select
         
    end function GvaICalculate
    
    
    function GvaCalculate(year,i)result(detgva)
        implicit none
        integer,intent(in) :: year,i
        real:: detgva, z,s,xc,c,y
        select case (i)
            case(1)     
                xc = 2034.3967
                 c = 6.68142 * 10**8 
                 s = 2.86517
                 y = 6.29316 * 10**8     !61
            case(2)
                xc = 2035.10881
                 c = 8.46801 * 10**7
                 s = 3.34116
                 y = 7.91103 * 10**7   !62
            case(3)
               xc = 2017.78023
                 c = 1096449.89119
                 s = 5.62456
                 y = 891800.88752  !64
            end select
             z = (year - xc)/s
             detgva =   c*(1/s*(-4*EXP(2*z)/(EXP(2*z) - 1)**2) + s/(year-xc)**2)  
    end function GvaCalculate
    
     function PopICalculate(year,i)result(detPOPWUI)
        implicit none
        integer,intent(in) :: year,i
        real:: detPOPWUI, z,s,xc,c,y
        select case (i)
            case(1)     
                xc =29.60808
                 c =-8.71325
                 s = -2.13837
                 y = 26.13392    !61
                  z = ((year-1967+1) - xc)/s
             detPOPWUI =   c*(1/s*(-4*EXP(2*z)/(EXP(2*z) - 1)**2) + s/((year-1967+1)-xc)**2)  
              !POPWUI = 31
            case(2)
                xc = 39.812
                 c = 14.223333
                 s = 3.91227
                 y = 20.48584   !62
                  z = ((year-1967+1) - xc)/s
             detPOPWUI =   c*(1/s*(-4*EXP(2*z)/(EXP(2*z) - 1)**2) + s/((year-1967+1)-xc)**2)  
              !POPWUI = 16
            case(3)
              detPOPWUI = 0
            end select
            
    end function PopICalculate
    
    function PopCalculate(year,i)result(population)
        implicit none
        integer,intent(in) :: year,i
        real:: population
        select case (i)
            !case(1)     
            !    population = (-8109/(year-1964+21.88)+476.8 ) !C260
            !case(2)
            !    population = (-4796/(year-1964+13.52)+375.5 ) !C28
            !case(3)
            !    population = (-3772/(year-1964+15.86)+233.5 ) !C218
            !case(4)
            !    population = (-6126/(year-1964+24.94)+289.6 ) !C36
            !case(5)
            !    population = (-4042/(year-1964+14.07)+314.6 ) !C37
            !case(6)
            !    population = (-10010/(year-1964+28.55)+462.6 ) !C38
            !case(7)
            !    population = (-1617/(year-1964+21.12)+118.7 ) !C263
            !case(8)
            !    population = (-7637/(year-1964+16.88)+632.1 ) !C264
            !!case(9)
            !!    population = (-99240/(year-1999+246.1)+433.3 ) !C260
            !case(9)
            !    population =(5407*log(year-1964+471.7)-32980) !C265
            !case(10)
            !    population = (-10760/(year-1964+24.03)+639.7 ) !C266
            !case(11)
            !    population = (-6786/(year-1964+12.91)+528.7 ) !C268
            !end select   
            !
            
            case(1)     
                population = 2158.68396 - 1355.70182 * EXP(-(year - 1967) / 34.40018)  !61
            case(2)
                population = 852.30955 - 569.20433 * EXP(-(year - 1967) / 16.88531)  !62
            case(3)
                population = 118.87394 - 99.393 * EXP(-(year - 1967) / 14.64994) !64
            end select
            
    end function PopCalculate

        
        
    end module