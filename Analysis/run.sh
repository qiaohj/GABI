for i in $(seq 1 60); do
  nohup Rscript N.Speciation.Extinction.r > "run_${i}.log" 2>&1 &
done

