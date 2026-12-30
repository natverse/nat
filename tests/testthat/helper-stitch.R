# The original version of stitch_neurons_mst (nat <= 1.11.1), kept unchanged as a
# reference: stitch_neurons_mst(algorithm = "igraph") must give the same results.
# nb this is slow for neurons with more than ~50 fragments
stitch_neurons_mst_classic <- function(x, threshold = Inf, k=10L) {
  #Step 1: First check if the input is fragmented and then proceed further..
  if(is.neuron(x)){
    if(x$nTrees == 1){
      return(x)
    }
  }
  
  #Step 2: Check input and convert to ngraph object..
  if(is.neuronlist(x)){
    if(length(x)==0) return(NULL)
    if(length(x)==1) return(x[[1]])
    
    for (baseidx in 1:(length(x)-1)){
      for (targetidx in (baseidx+1):length(x)) {
        # if there are any repeats in PointNo, augment those in subsequent neuron
        if(any(x[[baseidx]]$d$PointNo%in%x[[targetidx]]$d$PointNo)){
          x[[targetidx]]$d$PointNo=x[[targetidx]]$d$PointNo+max(x[[baseidx]]$d$PointNo)
          x[[targetidx]]$d$Parent=x[[targetidx]]$d$Parent+max(x[[baseidx]]$d$PointNo)
        }
      }
    }
    #Convert the neuronlist to list of ngraph objects..
    ngraph_list=nlapply(x, FUN = function(x) {as.ngraph(x, weights = T, method = 'seglist')})
    
    #Make a single ngraph object..
    ng=as.ngraph(igraph::disjoint_union(ngraph_list))
    
  } else if(is.neuron(x)) {
    ng = as.ngraph(x, weights = T)
  } else {
    stop("x must be a neuronlist or a neuron object!")
  }
  
  #make a copy of the master graph now..
  masterng <- ng
  
  #Step 3a: Find the rootnode of the largest cluster, this will be the rootnode of the stitched neuron..
  cc=igraph::components(ng)
  sorted=order(cc$csize, decreasing = T)
  root_points <- rootpoints(ng, original.ids = FALSE)
  master_root <- names(which(cc$membership[root_points] == sorted[1]))
  
  #Step 3b: Set the weights of existing edges to zero, so they are not affected by
  #any operations done below..
  igraph::E(ng)$weight = 0
  
  #Step 4: Find all the leaf nodes now, these are the potential sites to stitch..
  root_id <- which(names(V(ng)) == master_root)
  leaves = 1:length(V(ng))#actually use all of them including the root
  
  #Step 5: Create list of edges that will be added (from potential sites..) and compute the distances between them..
  #Now divide them into clusters and compute combinations among them..
  cc_membership <- unique(cc$membership)
  combedge_start <- NULL
  combedge_stop <- NULL
  
  xyz <- xyzmatrix(x) #for using with knn..
  
  ccsort=order(cc$csize, decreasing = TRUE)
  for (i in 1:(length(cc_membership)-1)){
    for (j in (i+1):length(cc_membership)) {
      clusterbaseidx=ccsort[i]
      clustertargetidx=ccsort[j]
      leaves_base <- intersect(leaves, which(cc$membership == clusterbaseidx))
      leaves_target <- intersect(leaves, which(cc$membership == clustertargetidx))
      
      #take the locations of pts in base leaf and target leaf..
      base_pt=xyz[leaves_base,]
      target_pt=xyz[leaves_target,]
      
      #find the pts nearest in base leaf to the target leaf..
      minval <- min(k,length(leaves_base),length(leaves_target))
      if(minval == 1){#For processing point inputs..
        if(!is.matrix(base_pt)){base_pt = t(base_pt)}
        if(!is.matrix(target_pt)){target_pt = t(target_pt)}
      }
      nnres=nabor::knn(base_pt, target_pt, k=minval) #Get k nearest pts in base_pt
      
      
      sortedvals <- sort(nnres$nn.dists,index.return = T)
      sortedidx <- arrayInd(sortedvals$ix, dim(nnres$nn.dists))
      
      #The first column here is coresponds to 'leaves_target', the second to 'leaves_base'
      targetpt_idx = sortedidx[1:minval,1]
      basept_idx_temp = sortedidx[1:minval,2]
      
      basept_idx = NULL
      for (bpidx in 1:length(basept_idx_temp)){
        basept_idx  = c(basept_idx,nnres$nn.idx[targetpt_idx[bpidx],basept_idx_temp[bpidx]])
      }
      
      trunc_base <- leaves_base[basept_idx]
      trunc_target <- leaves_target[targetpt_idx]
      
      #based on the nearest points in base cluster, but all pts in target cluster..
      leaves_combo <- expand.grid(trunc_base,leaves_target) 
      #Only based on actual nearest points in both clusters..
      #leaves_combo <- cbind(trunc_base,trunc_target) 
      
      
      #leaves_combo <- expand.grid(leaves_base,leaves_target)
      combedge_start <- c(combedge_start,leaves_combo[,1])
      combedge_stop <- c(combedge_stop,leaves_combo[,2])
    }
    
  }
  
  #edge_list <- utils::combn(leaves,m =2)
  edge_list <- rbind(combedge_start,combedge_stop)
  
  
  starts<-edge_list[1,]
  stops<-edge_list[2,]
  
  # nb drop = FALSE to ensure that we always have a matrix
  vecs=xyz[stops, , drop=FALSE] - xyz[starts, , drop=FALSE]
  weights=sqrt(rowSums(vecs*vecs))
  
  #Step 6: Add those edges and create a new graph..
  mod_graph <- igraph::add_edges(ng,as.vector(edge_list),"weight"= weights)
  
  #Step 7: Find the minimum spanning tree of the new graph..
  mst <- igraph::mst(mod_graph)
  
  #Step 8: Find the new edges added by the mst..
  new_edges <- igraph::difference(igraph::E(mst),igraph::E(masterng))
  
  newedge_list <- igraph::as_ids(new_edges)
  
  rawel <- igraph::ends(mst,new_edges)
  weight_attr <- igraph::edge_attr(graph = mst, 'weight', index = new_edges)
  nodenames <- names(igraph::V(masterng))
  
  #Step 9: Now add the new edges in the master graph vertex by vertex..
  stitchedng <- masterng
  for (idx in 1:nrow(rawel)) {
    vertex_ids <- match(rawel[idx, ], nodenames)
    if (isTRUE(is.finite(threshold))){
      #Choose only those edges that are below a certain threshold..
      if(weight_attr[idx]<=threshold){
        stitchedng <- igraph::add_edges(stitchedng, c(vertex_ids[[1]], vertex_ids[[2]]), 
                                        "weight" = weight_attr[idx])
      }else{
        warning(paste0("Could not connect two vertices as edge length", 
                       round(weight_attr[idx],digits = 2), " is above threshold"))
      }
    } else {
      stitchedng <- igraph::add_edges(stitchedng, c(vertex_ids[[1]], vertex_ids[[2]]), 
                                      "weight" = weight_attr[idx])
    }
  }
  
  #Step 10: Now keep only vertices that are connected to the master root and cross verify the same..
  cc_stitched=igraph::components(stitchedng)
  stitchedroot_id <- which(names(V(stitchedng)) == master_root)
  verticestoprune <- which(cc_stitched$membership != cc_stitched$membership[stitchedroot_id])
  sorted=order(cc_stitched$csize, decreasing = T)
  if(sorted[1] != cc_stitched$membership[stitchedroot_id]){
    warning("The root node doesn't belong to the largest fragment")
  }
  
  stitchedng=igraph::delete_vertices(stitchedng, verticestoprune)
  
  #Step 11: Set the root of the stitched graph now..
  stitchedneuron <- as.neuron(stitchedng, origin = master_root)
  if(stitchedneuron$nTrees!= 1){
    stop('The neuron being returned has multiple fragments')}
  stitchedneuron
}

# A neuron made of random fragments
# @param grid Use whole number coordinates so that many distances are equal
fragmented_test_neuron <- function(npoints, nfragments, grid = TRUE) {
  parent <- c(-1, vapply(seq_len(npoints - 1), function(i) sample(i, 1), 1))
  parent[sample(2:npoints, nfragments - 1)] <- -1
  xyz <- if (grid) {
    # sample without replacement so that every point has a unique position
    allpos <- as.matrix(expand.grid(X = 0:7, Y = 0:7, Z = 0:7))
    allpos[sample(nrow(allpos), npoints), ]
  } else matrix(rnorm(3 * npoints, sd = 10), ncol = 3, 
                dimnames = list(NULL, c("X", "Y", "Z")))
  as.neuron(data.frame(PointNo = seq_len(npoints), Label = 2L, xyz, W = 1,
                       Parent = parent))
}
