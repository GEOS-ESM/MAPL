from scipy.io import FortranFile
import numpy as np
from datetime import datetime

def get_record_info(input_file,year):

   binary_file = FortranFile(input_file,'r')
   nrec=0
   year_start = None
   year_end = None
   while True:
       try:
          hdr = binary_file.read_reals(dtype=np.float32)
       except (OSError):
          break
       bin_var = binary_file.read_reals(dtype=np.float32)
       record_size = bin_var.size
       nrec=nrec+1
       if year != None:
          int_time = hdr.astype(int)
          mid_time = compute_time_midpoint(int_time)
          current_year = mid_time.year
          if (year_start == None) and (current_year ==year):
             year_start=nrec
          if (year_start != None) and (current_year != year) and (year_end == None):
             year_end=nrec-1

   binary_file.close()
   return nrec,record_size,year_start,year_end

def compute_time_start_end(int_time):
      time1 = datetime(int_time[0],int_time[1],int_time[2],hour=int_time[3],minute=int_time[4],second=int_time[5])
      time2 = datetime(int_time[6],int_time[7],int_time[8],hour=int_time[9],minute=int_time[10],second=int_time[11])
      return time1,time2

def compute_time_midpoint(int_time):
      time1,time2 = compute_time_start_end(int_time)
      mid_time = time1+(time2-time1)/2 
      return mid_time

def compute_time_bounds(bounds,ref_time):
   nbounds = len(bounds)
   time_bnds = np.zeros((nbounds,2),dtype=np.float64)
   for i,(start,end) in enumerate(bounds):
       time_bnds[i,0] = (start-ref_time).total_seconds()/60./60./24.
       time_bnds[i,1] = (end-ref_time).total_seconds()/60./60./24.
   return time_bnds

def add_time_variables(ncfid,time_dim_size):
   ncfid.createDimension('time',time_dim_size)
   if 'nv' not in ncfid.dimensions:
      ncfid.createDimension('nv',2)
   timeVar = ncfid.createVariable("time",'f8',"time")
   timeBndsVar = ncfid.createVariable("time_bnds",'f8',("time","nv"))
   return timeVar,timeBndsVar

def write_time_variables(timeVar,timeBndsVar,mid_times,bounds):
   ref_time = mid_times[0]
   setattr(timeVar,'standard_name','time')
   setattr(timeVar,'units','days since '+str(ref_time))
   setattr(timeVar,'bounds','time_bnds')
   timeVar[:] = compute_time_variable(mid_times)
   timeBndsVar[:,:] = compute_time_bounds(bounds,ref_time)

def compute_time_variable(mid_times):
   ndates = len(mid_times)
   times = np.zeros(ndates,dtype=np.float64)
   i=0
   for time in mid_times:
       dt = time - mid_times[0]
       seconds = dt.total_seconds()
       times[i] = seconds//60//60//24
       i=i+1
   return times
