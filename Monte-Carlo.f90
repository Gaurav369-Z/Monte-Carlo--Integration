program Monte_Carlo
    implicit none
    integer :: n,i
    real :: a,b,In,avg,x,s
    
    print*,"Enter lower limit"
    read*, a
    
    print*,"Enter upper limit"
    read*, b
    
    n = 100000
    s = 0 
    
    do i=1,n
        call random_number(x)
        x = a + (b-a)*x 
        s = s +  f(x)
    end do 
    
    avg = s/n 
    In = (b-a)*avg
    
    print*,"I :" , In 
    
contains
    
    real function f(x)
        real :: x 
        f = x*sin(x)
    end function f
    
end program Monte_Carlo
    
