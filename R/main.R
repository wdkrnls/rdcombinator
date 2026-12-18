

#' Package global variables.
#' @export
rdc_globals = new.env()

#' Get RDC global variable.
#' @param x String Scalar name of global parameter.
#' @param ... Extra arguments to get.
#' @return Anything.
#' @export
rdc_get = function(x, ...) {
  stopifnot("Let's keep it to one variable requested at a time please." = length(x) == 1)
  stopifnot("The key should be a character string." = is.character(x))
  stopifnot("The requested key doesn't exist yet. Is it a typo?" = x %in% ls(rdc_globals))
  get(x, envir = rdc_globals, ...)
}

# You can change your required edge attributes by altering this global variable.
assign("required_edges", c("weight", "fraction", "amount"), envir = rdc_globals)

# You can change your required node attributes by altering this global variable.
assign("required_nodes", "role", envir = rdc_globals)

#' Make an educated guess whether something is a serialized tree representation.
#'
#' This educated guess depends on some conventions I follow where I tend to name thins with
#' only letters or numbers separated by hyphens.
#' @param x Character.
#' @importFrom stringr str_sub str_detect str_count
#' @return Logical.
#' @export
could_be_tree_serialization = function(x) {
  stopifnot(is.character(x))
  str_sub(x, 1, 1) == "{" & str_sub(x, -1, -1) == "}" & str_detect(x, "^[{}a-zA-Z0-9-]+$") & str_count(x, "\\{") == str_count(x, "\\}")
}

#' Find the depth of a list tree intermediate tree representation.
#' @param x List.
#' @return Integer(1).
list_tree_depth = function(x) {
  # TODO:
  # This might be better called list depth.
  ifelse(is.list(x), 1L + max(c(0L, vapply(x, list_tree_depth, 1L))), 0L)
}

#' Convert a serialization of a tree structure into an intermediate
#' R representation built on top of lists.
#' @param x Character(1) serialization format.
#' @return LTree list tree object.
#' @export
deserialize_list_tree = function(x) {
  # TODO:
  # It might be better to consider writing a dedicated parser.
  stopifnot("Current implementation can deserialize only one tree at a time" = length(x) == 1,
            "The input is clearly not a tree serialization" = could_be_tree_serialization(x))
  o = x
  x <- gsub(pattern = "([^{}]+)", replacement = '"\\1"', x)
  x <- gsub(pattern = "\\{", replacement = "list(", x)
  x <- gsub(pattern = "\\}", replacement = ")", x)
  x <- gsub(pattern = '"l', replacement = '", l', x)
  x <- gsub(pattern = ')l', replacement = '), l', x)
  y = parse(text = x)
  z = eval(y)
  d = list_tree_depth(z)
  structure(z, class = "ltree", original = o, depth = d)
}

#' Print method for list trees.
print.ltree = function(x) {
  cat("List Tree of depth", paste0(attr(x, "depth"),":"), attr(x, "original"), "\n")
}

#' Test whether an object is a List Tree.
#' @param x Object.
#' @return Logical(1).
is_list_tree = function(x) {
  inherits(x, "ltree")
}

#' Find the parent slot of the list tree.
#' @param x LTree or derived thing.
#' @return Character(1).
list_tree_parent = function(x) {
  x[[1]]
}

#' Find the child slots of a list tree. This does not include later descendants.
#' @param x LTree list tree.
#' @return List.
list_tree_children = function(x) {
  vapply(x[-1], list_tree_parent, "name")
}

#' Find the descendants of a list tree.
#' @param x LTree list tree.
#' @return List.
list_tree_descendants = function(x) {
  x[-1]
}

#' Given a list representation of a tree, serialize it into a character string.
#' @param x List
#' @return Character(1).
#' @export
serialize_list_tree = function(x) {
  p = list_tree_parent(x)
  d = list_tree_descendants(x)
  inside = paste(vapply(d, serialize_list_tree, ""), sep = "", collapse = "")
  paste0("{", p, inside, "}")
}

#' Nuclear family data frame.
#' @param x LTree.
#' @return Data Frame.
#' @importFrom tibble tibble
nuclear_family = function(x) {
  tibble(parent = list_tree_parent(x), child = list_tree_children(x))
}

#' Extended family is an edge list.
#' @param x LTree.
#' @importFrom dplyr bind_rows
#' @importFrom purrr map_dfr
#' @importFrom tibble tibble
#' @return Data Frame.
extended_family = function(x) {
  if(length(x) == 0) {
    return(tibble())
  }

  bind_rows(nuclear_family(x),
            map_dfr(list_tree_descendants(x), extended_family))
}

#' Convert an igraph tree into a family edge list.
#' @param x Graph.
#' @return Data Frame
#' @importFrom tibble as_tibble
#' @importFrom igraph as_edgelist
#' @export
tree_family = function(x) {
  y = as_edgelist(x)
  colnames(y) <- c("parent", "child")
  as_tibble(y)
}

#' Convert an igraph tree into a family edge list.
#' @param x Graph.
#' @return Data Frame
#' @importFrom tibble as_tibble
#' @importFrom igraph as_edgelist
#' @export
tree_family_with_index = function(x) {
  fmly = tree_family(x)
  fmly <- mutate(fmly, index = row_number())
  select(fmly, index, parent, child)
}

#' Get a table of tree nodes.
#' @param x Graph.
#' @return Data Frame.
#' @importFrom igraph V
#' @importFrom tibble tibble
#' @export
tree_census = function(x) {
  v = V(x)
  tibble(reference = names(v))
}

#' Get a table of tree nodes like tree_census but with an index.
#' @param x Graph.
#' @return Data Frame
#' @importFrom dplyr mutate select row_number
#' @export
tree_census_with_index = function(x) {
  cens = tree_census(x)
  cens <- mutate(cens, index = row_number())
  select(cens, index, reference)
}

#' Find the parent nodes within the family edge list data frame.
#' @param x Data Frame.
#' @return Character.
family_parent = function(x) {
  stopifnot("Family object should be rectangular" = is.data.frame(x))
  unique(x$parent)
}

#' Build a list of hybrid list tree units from a family edge list data
#' frame.
#' @param x Data Frame.
#' @return List.
#' @importFrom dplyr pull filter
family_units = function(x) {
  ps = family_parent(x)
  lapply(ps, function(p) {
    c(p, lapply(pull(filter(x, parent == p), "child"), list))
  })
}

#' Remove vines from list trees
#'
#' Given a malformed list tree created by rapply where branches
#' are extended with extra list parts: called vines, return a
#' new list which removes these.
#'
#' @seealso The `family_list_tree` procedure calls this function.
#' @param x List.
#' @return List.
trim_vines = function(x) {
  n = length(x)
  if(n == 0) {
    return(NULL)
  }
  if(n == 1) {
    if(is_vine(x)) {
      return(trim_vines(x[[1]]))
    } else {
      return(x)
    }
  }  else {
    return(Map(trim_vines, x))
  }
}

#' Family root
family_root = function(x) {
  x[[1]]
}

#' Family descendants.
family_descendants = function(x) {
  x[-1]
}

#' Test whether the object supplied is a list without a parent
#' element.
#' @param x Object with a length.
#' @return Logical(1).
is_vine = function(x) {
  length(x) == 1 && all(vapply(x, is.list, TRUE))
}

#' Export a list tree object
#'
#' Export an edgelist "family" data frame back into the list representation of
#' a tree which can be serialized.
#' @param x Data Frame edge list.
#' @return LTree.
family_list_tree = function(x) {
  F = family_units(x)
  R = family_root(F)
  D = family_descendants(F)
  for(d in D) {
    p = list_tree_parent(d)
    R <- rapply(R, function(x) if(identical(x, p)) {
      c(p, list_tree_descendants(d))
    } else {
      x
    }, how = "list")
  }
  z = trim_vines(R)
  d = list_tree_depth(z)
  o = serialize_list_tree(d)
  structure(z, class = "ltree", original = o, depth = d)
}

#' Import rooted tree into igraph
#'
#' Start from the serialized version.
#'
#' @param x Character(1).
#' @return IGraph.
#' @importFrom igraph graph_from_edgelist
#' @export
import_rooted_tree = function(x) {
  # TODO:
  # In this method, there are no edge or node attributes. It would
  # worth considering adding an additional argument to provide them.
  y = deserialize_list_tree(x)
  z = extended_family(y)
  graph_from_edgelist(as.matrix(z))
}

#' @rdname import_rooted_tree
#' @export
import_tree = import_rooted_tree

#' Find the root vertex of a tree.
#'
#' If there is more than one root, then you don't have a tree. You could have a
#' forest or a more general graph.
#' @param x Graph which we assume has already been checked to ensure it is a tree.
#' @importFrom igraph neighbors V is_igraph
#' @return Integer vertex index.
#' @export
tree_root = function(x) {
  stopifnot(is_igraph(x))
  # Roots are nodes with no incoming edges and thus no neighbors making those non-existent edges.
  which(vapply(V(x), function(y) length(neighbors(x, y, mode = "in")) == 0, TRUE))
}

#' Find all the leafs on a tree.
#' @param x Graph which we assume has already been checked to ensure it is a tree.
#' @importFrom igraph neighbors V
#' @return Integer vertex index.
#' @export
tree_leaf = function(x) {
  stopifnot(is_igraph(x))
  # Leafs are nodes with no outgoing edges and thus no neighbors accepting those non-existent edges.
  which(vapply(V(x), function(y) length(neighbors(x, y, mode = "out")) == 0, TRUE))
}

#' Find all of the branches on a tree
#'
#' A branch is defined as a vertex in which there are either additional branches
#' or leaves attached to it. It's not a branch if it's the root or a leaf.
#'
#' @param x Graph which we assume has already been checked to ensure it is a tree.
#' @param min_depth Integer(1) minimum number of branches or leafs under the given branch.
#' @importFrom igraph neighbors V
#' @return Integer vertex index.
#' @export
tree_branch = function(x) {
  # TODO:
  # It might be nice to be able to filter to a subset of branches which possess some
  # attractive properties. For example: filter to all branches with at least K outwardly
  # connected vertices.
  stopifnot(is_igraph(x))
  v = V(x)
  # TODO:
  # v might be conveniently added as an argument to this function in the future to save
  # just a little work for the scaling case.
  which(vapply(v, function(y) {
    n = length(neighbors(x, y, mode = "out"))
    m = length(neighbors(x, y, mode = "in"))
    n > 0 && m > 0
  }, TRUE))
}

#' Test whether an igraph object is tree-like.
#'
#' The main thing being that it is a directed acyclic graph with one root.
#'
#' A better name might be: `is_treeish` since this is largely the same data
#' structure which you have with git repositories.
#'
#' @seealso Look at `is_standard_tree` which must be "treelike" and have the required metadata.
#' @param x IGraph graph object.
#' @return Logical(1).
#' @importFrom igraph is_dag is_igraph
#' @export
is_treelike = function(x) {
  # TODO:
  # igraph now exports an is_tree function. It produces slightly different
  # answers than this one because we strictly aren't just dealing with trees.
  # Our data structure can accept nodes being connected from multiple branches
  # as this happens a lot in real trees. So, we had to rename to `treelike`.
  if(!is_igraph(x)) {
    return(FALSE)
  }
  d = is_dag(x)
  if(!d) {
    return(FALSE)
  }
  r = tree_root(x)
  length(r) == 1
}

#' @importFrom igraph is_tree
#' @export
igraph::is_tree

#' Test if a number exists on the simplex.
#'
#' This is fancy jargon for saying it is between zero and one.
#' @param x Numeric.
is_fraction = function(x) {
  x <= 1 & x >= 0
}

#' Test if an object is a canonical rooted tree.
#'
#' A standard rooted tree follows some extra conventions in practice. These
#' are useful to check.
#' @param x Tree
#' @param tolerate_missing Numeric fraction missing.
#' @importFrom purrr map_lgl
#' @importFrom igraph edge_attr_names is_tree edge_attr
is_standard_tree = function(x, tolerate_missing = 0.1) {
  stopifnot(is_fraction(tolerate_missing))
  if(! is_treelike(x)) {
    return(FALSE)
  }
  req_edges = intersect(rdc_get("required_edges"),
                        edge_attr_names(x))

  has_atleast_one_required_edge_name =
    length(req_edges) > 0

  if(! has_atleast_one_required_edge_name) {
    return(FALSE)
  }

  these_are_numbers =
    all(map_lgl(req_edges, ~ is.numeric(edge_attr(x, .x))))

  if(! these_are_numbers) {
    return(FALSE)
  }

  the_vast_majority_are_not_missing =
    all(map_lgl(req_edges, ~ mean(is.na(edge_attr(x, .x))) < tolerate_missing))

  if(! the_vast_majority_are_not_missing) {
    return(FALSE)
  }

  has_atleast_one_required_node_name =
    any(rdc_get("required_nodes") %in% vertex_attr_names(x))

  if(! has_atleast_one_required_node_name) {
    return(FALSE)
  }
  TRUE
}

#' Guess a readable height of a text box for plotting
#'
#' Automatically compute the height of a text box for display with igraph.
#'
#' @param x Character.
#' @param scale_width Numeric(1) multiplier.
#' @param scale_height Numeric(1) multiplier.
#' @return List(2) of numeric sizes of equal length.
#' @importFrom stringr str_count
autosize_textbox = function(x, scale_width = 100, scale_height = 200) {
  nbreaks = str_count(x, pattern = "\n")
  len = nchar(x)
  list(width  = scale_width*(strwidth(x) + strwidth("oo")),
       height = (1 + nbreaks)*scale_height*strheight("I"))
}

#' Guess a readable width for a text box when plotting
#'
#' Automatically compute the width of a numerically supplied edge width.
#' @param x Numeric.
#' @param scale Numeric(1).
#' @param min Numeric(1).
#' @param max Numeric(1).
#' @return Numeric.
autosize_edgewidth = function(x, scale = 40, min = 0.5, max = 100) {
  pmin(pmax(scale*x, min), max)
}

#' Plot the tree with igraph plotting methods.
#'
#' The arguments use infilling to try to deal with NA values.
#'
#' vertex.label
#' vertex.cex
#' vertex.shape
#' vertex.size
#' vertex.size2
#' edge.width
#' edge.label
#'
#' @param x Graph tree.
#' @param edge_label Character edge attribute name.
#' @param edge_width Character edge attribute name.
#' @param node_label Character node attribute name.
#' @param node_color Character node attribute name.
#' @param color_fun Function.
#' @param edge_label_fun Function.
#' @param node_label_fun Function.
#' @param show_legend Logical(1) if node_color is set.
#' @return Nothing. Just show the plot.
#' @importFrom igraph layout_as_tree edge_attr_names
#' @export
tree_plot = function(x, edge_label = NULL, edge_width = NULL,
                     node_label = "name", node_color = NULL,
                     color_fun = function(x) "lightblue",
                     edge_label_fun = identity, node_label_fun = identity,
                     show_legend = TRUE, legend_placement = c("topleft", "bottomleft", "left", "topright", "right", "bottomright", "bottom")) {
  legend_placement = match.arg(legend_placement)
  stopifnot(is_treelike(x))
  lay = horizontal_tree_layout(x)
  infill_attr = function(name, kind = c("node", "edge")) {
    if(is.null(name)) {
      return(NULL)
    }
    kind <- match.arg(kind)
    get_attr = if(kind == "node") vertex_attr else edge_attr
    infill(lapply(name, function(n) get_attr(x, n)))
  }

  vlab = node_label_fun(infill_attr(node_label, "node"))
  elab = edge_label_fun(infill_attr(edge_label, "edge"))
  ewid = infill_attr(edge_width, "edge")
  plot(0, type="n", ann=FALSE, axes=FALSE, xlim=extendrange(lay[,1]),
       ylim=extendrange(lay[,2]))
  vbox = autosize_textbox(vlab)
  vcol = infill_attr(node_color, "node")
  uvcol = unique(vcol)
  uvcol <- ifelse(is.na(uvcol) | uvcol == "", "(unassigned)", uvcol)
  ebox = autosize_edgewidth(ewid)
  plot(x,
       rescale = FALSE,
       add = TRUE,
       layout = lay,
       vertex.label = vlab,
       vertex.label.cex = 1,
       vertex.shape = "rectangle",
       vertex.size = vbox$width,
       vertex.size2 = vbox$height,
       vertex.color = color_fun(vcol),
       edge.width = ebox,
       edge.label = elab)
  if(!is.null(vcol) && show_legend) {
    legend(legend_placement, legend = uvcol, pch=22,
           col="#777777", pt.bg=color_fun(uvcol), pt.cex=2, cex=.8, bty="n", ncol=1)
  }
}

#' Extract the leaf from the current tree path
#'
#' This expects a character string or corresponding igraph data structure refering
#' to tree paths. These can come from `all_simple_paths` in the `igraph` package.
#' @param x Character from `all_simple_paths` or related procedure.
#' @return Character.
#' @export
tree_path_leaf = function(x) {
  if(is.character(x)) {
    y = x[length(x)]
    return(y)
  }
  if(is(x, "igraph.vs")) {
    return(names(x)[length(x)])
  }
  if(is.list(x)) {
    return(vapply(x, tree_path_leaf, "A"))
  }
  stop("Unexpected input.")
}

#' Test whether the graph is empty
#'
#' An empty graph has no nodes or vertices.
#' @param x Graph.
#' @return Logical(1) whether there are any nodes or vertices.
#' @importFrom igraph gorder gsize
is_empty_graph = function(x) {
  # TODO:
  # I vaguely remember having trouble exporting gorder and gsize which is
  # why they are prefixed here. Is this still a problem?
  stopifnot(is_igraph(x))
  o = igraph::gorder(x) # vertex count
  s = igraph::gsize(x)  # edge count
  o == 0 && s == 0
}

#' Find aggregated components (as a vector)
#'
#' Compute the aggregation of all terminal components when aggregated at the root
#' of the tree. Return a named numeric vector.
#'
#' @seealso Look at `tree_root_aggregation` which uses this but returns a data frame.
#' @param x Graph igraph object representing tree.
#' @param branch Character(1) name of the edge attribution which holds the partition.
#' @param root Vertex.
#' @param leaf Vertex.
#' @param leaf_attribute Character(1) node attribute of partition.
#' @param part Character(1) backwards compatible branch.
#' @return Numeric
#' @importFrom igraph E all_simple_paths edge_attr is_igraph vertex_attr
tree_root_aggregation_vector = function(x, branch, root = tree_root(x), leaf = tree_leaf(x), leaf_attribute = "name", part = branch) {
  # TODO:
  # Document how missing vertex attributes affect the result.
  stopifnot(is_igraph(x))
  if(is_empty_graph(x)) {
    return(numeric())
  }
  path = all_simple_paths(graph = x, from = root, to = leaf, mode = "out")
  cmpt = vapply(path, function(p) {
    # NOTE:
    # The "simple" property of DAGS is implicitly necessary here. It is used
    # for E to find appropriate edge indexes using paths.
    w = edge_attr(x, branch, index = E(graph = x, path = p))
    prod(w)
  }, 0.1)
  part = tree_path_leaf(path)
  names(cmpt) <- vertex_attr(x, leaf_attribute, index = part)
  sort(combined_sum(cmpt), decreasing = TRUE)
}

#' Find partition of aggregated components (as a data frame)
#'
#' Compute the aggregate partition of the tree by propagating to the root.
#'
#' This should essentially follow analogously with the law of total probability. Summing
#' the products of the multiple paths to leafs with the same role.
#' @param x Graph igraph object representing tree.
#' @param branch Character(1) name of the edge attribution which holds the partition.
#' @param root Vertex.
#' @param leaf Vertex.
#' @param quality Character(1) node attribute of partition.
#' @param leaf_attribute Character(1) deprecated argument name for setting.
#' @param part Character(1) deprecated argument name for branch.
#' @return Numeric
#' @importFrom igraph E all_simple_paths edge_attr is_igraph
#' @importFrom dplyr mutate select bind_rows everything
#' @importFrom tibble enframe
#' @export
tree_root_aggregation = function(x,
                                 branch,
                                 quality = "name",
                                 leaf_attribute = quality,
                                 part = branch,
                                 threads = parallel::detectCores(),
                                 ...) {
  if(is_igraph(x)) {
    xs <- list(x)
  } else {
    if(is.list(x)) {
      xs <- x
    } else {
      stop("Unknown object of class: ", class(x)[[1]])
    }
  }
  stopifnot("Argument list must be of all igraph objects." = all(vapply(xs, is_igraph, TRUE)),
            "Quality variable must be in all graphs." = all(vapply(xs, function(x) quality %in% vertex_attr_names(x), TRUE)))
  fun = function(y) {
    stopifnot(is_igraph(y))
    quality <- leaf_attribute
    branch  <- part
    root    = tree_root(y)
    res = tree_root_aggregation_vector(y, branch, leaf_attribute = quality)
    tab =  enframe(res, name = quality, value = branch)
    tab <- mutate(tab,
                  root = names(root),
                  "{{quality}}" := as.character({{quality}}))
    select(tab, root, c(quality, branch))
  }

  ys = parallel::mclapply(X = xs, FUN = fun, mc.cores = threads, ...)
  ys <- lapply(seq_along(ys), function(i) mutate(ys[[i]], graph = i))
  tab = bind_rows(ys)
  tab <- select(tab, tree = graph, everything())
  mutate(tab, "{{quality}}" := as.character({{quality}}))
  tab
}

#' Serialize the igraph object as text
#'
#' Given a tree igraph object, create the corresponding textual serialization.
#' @param x tree.
#' @return Character(1).
#' @export
export_tree = function(x) {
  # TODO:
  # Probably should document that this doesn't serialize attributes.
  stopifnot(is_treelike(x))
  fam = tree_family(x)
  ltree = family_list_tree(fam)
  serialize_list_tree(ltree)
}

#' Test if it could decorate the nodes of a tree
#'
#' Test whether the data frame contains vertex details which can be delivered to a network.
#' @family Tree decoration tools
#' @seealso `tree_census` which produces a data frame with references.
#' @param x Anything.
#' @return Logical(1).
is_node_frame = function(x) {
  if(!is.data.frame(x)) {
    return(FALSE)
  }
  nm = names(x)
  "reference" %in% nm
}

#' Test whether the data frame can deliver edge attributes.
#' @seealso `tree_family` which generates the skeleton version for an existing tree.
#' @family Tree decoration tools
#' @param x Data Frame.
#' @return Logical(1).
#' @export
is_edge_frame = function(x) {
  if(!is.data.frame(x)) {
    return(FALSE)
  }
  all(c("parent", "child") %in% names(x))
}

#' Extract names of proposed attribute columns
#'
#' Extract the names of the data frame which aren't from a node frame or an edge frame.
#' @family Tree decoration tools
#' @param x Data Frame.
#' @return Character.
dec_attributes = function(x) {
  nm = names(x)
  # TODO:
  # This character vector should probably be given a name
  nm[! nm %in% c("parent", "child", "index", "reference")]
}

#' Decorate a tree with attributes
#'
#' Decorate a tree with attributes taken from a data frame holding either node or edge attributes.
#' @param x Graph tree.
#' @param data Data Frame with attributes.
#' @return Graph tree.
#' @family Tree decoration tools
#' @importFrom dplyr inner_join
#' @importFrom igraph set_vertex_attr set_edge_attr
#' @examples
#' \dontrun{
#' # no examples yet
#' }
#' @export
decorate_tree = function(x, data) {
  can_deliver_vertex_attributes = is_node_frame(data)
  can_deliver_edge_attributes   = is_edge_frame(data)
  data_can_decorate_tree =
    can_deliver_vertex_attributes || can_deliver_edge_attributes
  stopifnot(is_treelike(x), data_can_decorate_tree)

  if(can_deliver_vertex_attributes) {
    # NOTE:
    # We need an index to pull off the inner join.
    cens = tree_census_with_index(x)
    y = inner_join(cens, data, by = "reference")
    if(nrow(y) == 0) {
      warning("No data references found in common with tree census.")
      return(x)
    }
    idx = y$index
    atts = dec_attributes(data)
    for(att in atts) {
      z = y[[att]]
      stopifnot(is.vector(z))
      x <- set_vertex_attr(graph = x, name = att, index = idx, value = z)
    }
  }

  if(can_deliver_edge_attributes) {
    # TODO:
    # Instead of relying on an index column not existing it would be cleaner
    # to use a column called '.index'.
    stopifnot("The supplied data frame contains an 'index' column. Please rename!" =
                ! "index" %in% names(data))
    fams = tree_family(x)
    fams$index = seq_len(nrow(fams))
    y = inner_join(fams, data, by = c("parent", "child"))
    idx = y$index
    atts = dec_attributes(data)
    for(att in atts) {
      z = y[[att]]
      stopifnot(is.vector(z))
      x <- set_edge_attr(graph = x, name = att, index = idx, value = z)
    }
  }
  # NOTE:
  # We return the tree so we can continue to decorate it or otherwise immutably
  # modify it in a running chain of commands through a pipe (e.g. %>% or |>).
  x
}

#' Decorate a tree with network flow weights
#'
#' Add quantitative weight attribute to graph by computing the product of the departure node
#' quantitative attribution and the edge quantitative attribute.
#'
#' This function fails when there is missing relation edge attribute data. For the purposes
#' of particular applications, it makes sense that missing data should be considered zeros
#' or perhaps some other default value. So, please make the appropriate adjustments.
#' @param x Graph igraph tree object.
#' @param weight_attrib Character(1) name of weight attribute to write.
#' @param node_attrib Character(1) name of node attribute to read.
#' @param edge_attrib Character(1) name of edge attribute to read.
#' @param error_on_missing Logical(1).
#' @family Tree decoration tools
#' @return Graph
#' @importFrom igraph E V edge_attr edge_attr<- tail_of vertex_attr tail_of edge_attr_names vertex_attr_names
#' @export
decorate_tree_flow_weights = function(x,
                                      weight_attrib = "weight",
                                      node_attrib = "total",
                                      edge_attrib = "fraction",
                                      error_on_missing = FALSE) {
  stopifnot(node_attrib %in% vertex_attr_names(x),
            edge_attrib %in% edge_attr_names(x),
            ! weight_attrib %in% edge_attr_names(x))
  e = E(x)
  v = V(x)
  y = edge_attr(x, name = edge_attrib, index = e)
  finite = is.finite(y)
  if(!all(finite)) {
    if(error_on_missing) {
      stop(paste0("Some ", edge_attrib, " data is missing. Aborting!"))
    }
    root = names(tree_root(x))
    warning("Filling in zeros for missing ", edge_attrib, " data in tree ", root, ".")
    edge_attr(x, name = edge_attrib, index = e[!finite]) <- 0
  }
  z = tail_of(x, e)
  w = vertex_attr(x, name = node_attrib, index = z)
  finite = is.finite(w)
  if(!all(finite)) {
    if(error_on_missing) {
      stop(paste0("Some ", weight_attrib, " data is missing. Aborting!"))
    }
    root = names(tree_root(x))
    warning("Filling in zeros for missing ", weight_attrib, " data in tree ", root, ".")
    edge_attr(x, name = weight_attrib, index = e[!finite]) <- 0
  }
  edge_attr(x, name = weight_attrib, index = e) <- w*y
  x
}

#' Remove tree decorations
#' Remove the values for attributes at the requested nodes or edges. If
#' all of the locations within the tree become NA for that attribute, then
#' recycle the attribute.
#' @family Tree decoration tools
#' @param x Graph.
#' @param data Data Frame.
#' @return Graph.
#' @importFrom igraph delete_vertex_attr vertex_attr edge_attr delete_edge_attr
#' @importFrom dplyr inner_join
#' @export
undecorate_tree = function(x, data) {
  can_deliver_vertex_attributes = is_node_frame(data)
  can_deliver_edge_attributes   = is_edge_frame(data)
  data_can_decorate_tree =
    can_deliver_vertex_attributes || can_deliver_edge_attributes
  stopifnot(is_treelike(x),
            data_can_decorate_tree)
  if(can_deliver_vertex_attributes) {
    cens = tree_census_with_index(x)
    y = inner_join(cens, data, by = "reference")
    idx = y$index
    atts = dec_attributes(data)
    for(att in atts) {
      z = y[[att]]
      stopifnot(is.vector(z))
      vertex_attr(graph = x, name = att, index = idx) <- NA
      if(all(is.na(vertex_attr(graph = x, name = att)))) {
        x <- delete_vertex_attr(graph = x, name = att)
      }
    }
  }
  if(can_deliver_edge_attributes) {
    stopifnot(! "index" %in% names(data))
    fams = tree_family(x)
    fams$index = seq_len(nrow(fams))
    y = inner_join(fams, data, by = c("parent", "child"))
    idx = y$index
    atts = dec_attributes(data)
    for(att in atts) {
      z = y[[att]]
      stopifnot(is.vector(z))
      edge_attr(graph = x, name = att, index = idx) <- NA
      if(all(is.na(edge_attr(graph = x, name = att)))) {
        x <- delete_edge_attr(graph = x, name = att)
      }
    }
  }
  x
}

#' Return a table of decorations on nodes.
#' @param Graph tree.
#' @return Data Frame
#' @family Tree decoration tools
#' @importFrom tibble as_tibble
#' @importFrom igraph vertex_attr
#' @importFrom dplyr rename select
#' @export
tree_node_decorations = function(x) {
  stopifnot(is_treelike(x))
  x <- as_tibble(vertex_attr(x))
  x <- rename(x, reference = name)
  select(x, reference, everything())
}

#' Return a table of decorations on edges
#' @param Graph tree.
#' @family Tree decoration tools
#' @return Data Frame
#' @importFrom tibble as_tibble
#' @importFrom igraph edge_attr
#' @importFrom dplyr bind_cols
#' @export
tree_edge_decorations = function(x) {
  fmly = tree_family(x)
  bind_cols(fmly, as_tibble(edge_attr(x)))
}

#' Drop edges that are too deep
#'
#' This is an experimental helper function for [tree_subtree()].
#'
#' Assumes it is given a tree which has already been filtered down to nodes within it's neighborhood.
remove_edges_which_are_too_deep = function(x, depth, root = tree_root(x), leaf = tree_leaf(x)) {
  paths = all_simple_paths(x, from = root, to = leaf, mode = "out")
  wrong_edges = unique(unlist(lapply(paths, function(path) {
    n = length(path)
    if(n == depth + 2) {
      i = (depth+1):n
      e = names(path[i])
      return(paste(e, collapse = "|"))
    }
    if(n > depth + 2) {
      warning("Invalid logic! Please check example and edit function.")
    }
    character(0)
  })))
  delete_edges(x, edges = wrong_edges)
}


#' Find a subtree of the tree
#'
#' Return a new tree which may re-root the tree, discarding all former
#' parents of the root. It may also discard all children of the tree
#' beyond a maximum depth.
#'
#' A special case is the original tree. That is the default.
#' @param x Graph tree.
#' @param depth Integer(1) depth of the tree to inspect.
#' @param root Vertex(1) or Integer(1) index of the root of the tree.
#' @return Graph which has probably been rerooted.
#' @importFrom dplyr first
#' @importFrom igraph neighborhood induced_subgraph diameter
#' @export
tree_subtree = function(x, depth = diameter(x), root = tree_root(x)) {
  stopifnot("Depth must be a scalar"     = length(depth) == 1,
            "Depth must be non-negative" = depth >= 0,
            "Depth must be an integer"   = depth %% 1 == 0)
  # TODO:
  # Document why `first` is used here.
  nbrh = first(neighborhood(graph = x, order = depth, nodes = root, mode = "out"))
  y = induced_subgraph(x, nbrh)
  # TODO:
  # Seems like this might benefit by some more general aggregation facility
  remove_edges_which_are_too_deep(y, depth, root)
}


#' Test if a path is "trimmed"
#'
#' Predicate to keep paths where some quality is either entirely absent or present
#' only at the end of the path. That is what "trimmed" means. If something is present,
#' it should only be present once: at the end.
#'
#' This is very similar to `path_has_distinct_leaf`. The only difference is that we
#' also allow the path to not have the setting at all here. There it must be there.
#' @family tree filter predicates
#' @param quality Character(1) attribute which may be trimmed.
#' @param setting Character(1) corresponding set level of that attribute.
#' @return Function Graph Path -> Logical(1).
#' @export
path_is_trimmed = function(quality, setting) {
  stopifnot(is_scalar(quality), is_scalar(setting))
  function(x, path) {
    stopifnot(is_igraph(x), is_index(path))
    z = vertex_attr(x, name = quality, index = V(x)[path])
    n = length(z)
    m = sum(z == setting)
    if(m == 0) {
      return(TRUE)
    }
    m == 1 && z[n] == setting
  }
}

#' Test if a path has a distinct leaf
#'
#' Predicate to keep paths only where some quality is present at the end of the path
#' and nowhere else.
#' @family tree filter predicates
#' @param quality Character(1).
#' @param setting Character(1).
#' @return Function Graph Path -> Logical(1).
#' @export
path_has_distinct_leaf = function(quality, setting) {
  stopifnot(is_scalar(quality), is_scalar(setting))
  function(x, path) {
    stopifnot(is_igraph(x), is_index(path))
    z = vertex_attr(x, name = quality, index = V(x)[path])
    n = length(z)
    m = sum(z == setting)
    m == 1 && z[n] == setting
  }
}

#' Test if a path as an indistinct leaf
#'
#' Predicate to keep paths only where some quality is present both at the end of the path
#' as well as at an earlier branch.
#' @family tree filter predicates
#' @param quality Character(1).
#' @param setting Character(1).
#' @return Function Graph Path -> Logical(1).
#' @export
path_has_undistinct_leaf = function(quality, setting) {
  # TODO:
  # Grammar in procedure name is questionable.
  stopifnot(is_scalar(quality), is_scalar(setting))
  function(x, path) {
    stopifnot(is_igraph(x), is_index(path))
    # TODO:
    # Make a note about how vertices are indexed by paths. That is
    # confusing when you aren't already deep in igraph technicalities.
    z = vertex_attr(x, name = quality, index = V(x)[path])
    n = length(z)
    m = sum(z == setting)
    m > 1 && z[n] == setting
  }
}

#' Higher order path quality test
#'
#' Predicate factory to keep paths only where some test is satisfied for a quality.
#' @family tree filter predicates
#' @param test Function.
#' @return Function Quality Setting -> Function Graph Path -> Logical(1).
#' @importFrom igraph vertex_attr is_igraph V
#' @export
path_nodes_meet_quality_test = function(test) {
  function(quality, setting) {
    stopifnot(is_scalar(quality), is_scalar(setting))
    function(x, path) {
      stopifnot(is_igraph(x), is_index(path))
      z = vertex_attr(x, name = quality, index = V(x)[path])
      test(z, setting)
    }
  }
}

#' Test if path nodes contain subsequence
#'
#' Predicate to keep paths only where some subsequence of settings are found for some quality.
#' @family tree filter predicates
#' @param quality Character(1).
#' @param setting Character sequence of settings.
#' @return Function Graph Path -> Logical(1).
#' @export
path_nodes_has_subseq = path_nodes_meet_quality_test(subseq_in)

#' Test if path contains subset of settings
#'
#' Predicate to keep paths only where some subset of settings are found for some quality.
#' @family tree filter predicates
#' @param quality Character(1).
#' @param setting Character sequence of settings.
#' @return Function Graph Path -> Logical(1).
#' @export
path_nodes_has_subset = path_nodes_meet_quality_test(subset_in)

#' Filter tree to paths which satisfy predicate
#'
#' A variety of predicates exist by default, including some for acting on edges
#' and some for acting on nodes. You can, of course, define your own.
#' @param x Graph representation of tree.
#' @param predicate Function.
#' @param root Vertex igraph objects, indices, or names.
#' @param leaf Vertex igraph objects, indices, or names.
#' @param negate Logical(1) whether to keep or negate the paths satisfying the predicate.
#' @return Graph which is a subgraph of the original graph.
#' @importFrom igraph all_simple_paths union induced_subgraph is_igraph make_empty_graph
#' @export
tree_filter = function(x, predicate, root = tree_root(x), node = c(tree_branch(x), tree_leaf(x)), negate = FALSE) {
  stopifnot(is_igraph(x), is.function(predicate), is.logical(negate), is_scalar(negate))
  path =  all_simple_paths(x, from = root, to = node, mode = "out")
  keep = vapply(path, function(p) predicate(x, p), TRUE)
  if(negate) {
    keep <- !keep
  }
  pset = path[keep] # drop non-selected paths
  pset <- Filter(function(x) !is.null(x), pset) # ignore NULL paths such as generated from NA
  if(length(pset) == 0) {
    return(make_empty_graph())
  }
  # TODO:
  # Where does this union call supposed to be looked up? igraph or dplyr. I don't see it
  # in importFrom!
  nodes = do.call(union, pset)
  induced_subgraph(x, vids = nodes)
}

#' Test if path edges all lay between quantities
#'
#' Test that all edges in the selected path exist within the desired bounds.
#' @family tree filter predicates
#' @param x Graph.
#' @param path Index for graph giving the path the potential branch follows from root to leaf.
#' @param quantity Character(1) edge attribute name corresponding to numeric quantity.
#' @param lower Numeric(1).
#' @param upper Numeric(1).
#' @param strict Logical(1).
#' @return Logical(1).
#' @export
path_edges_all_between = function(quantity, lower = -Inf, upper = Inf, strict = TRUE) {
  function(x, path) {
    stopifnot(is_igraph(x), is_index(path), quantity %in% edge_attr_names(x))
    y = edge_attr(x, quantity, index = E(x, path = path))
    if(strict) {
      all(y < upper & y > lower)
    } else {
      all(y <= upper & y >= lower)
    }
  }
}

#' Test that all edges in the selected path exist within the desired bounds.
#' @family tree filter predicates
#' @param x Graph.
#' @param path Index for graph giving the path the potential branch follows from root to leaf.
#' @param quantity Character(1) edge attribute name corresponding to numeric quantity.
#' @param lower Numeric(1).
#' @param upper Numeric(1).
#' @param strict Logical(1).
#' @param trans Function which transforms the resulting quantitative attribute.
#' @param test Function which summarizes the logical vector into a single logical value. Defaults to all,
#'   but could also be any or a more general check which says that most are.
#' @return Logical(1).
#' @importFrom igraph edge_attr_names is_igraph edge_attr
#' @export
path_edges_between = function(quantity, lower = -Inf, upper = Inf, strict = TRUE, trans = identity, test = all) {
  function(x, path) {
    stopifnot(is_igraph(x), is_index(path), quantity %in% edge_attr_names(x))
    y = edge_attr(x, quantity, index = E(x, path = path))
    y <- trans(y)
    if(strict) {
      test(y < upper & y > lower)
    } else {
      test(y <= upper & y >= lower)
    }
  }
}


#' Test that all edges in the selected path exist below an upper bound.
#' @param x Graph.
#' @param path Index for graph giving the path the potential branch follows from root to leaf.
#' @param quantity Character(1) edge attribute name corresponding to numeric quantity.
#' @param lower Numeric(1).
#' @param upper Numeric(1).
#' @param strict Logical(1).
#' @return Logical(1).
#' @export
path_edges_all_below = function(quantity, upper = Inf, strict = TRUE) {
  path_edges_all_between(quantity, upper = upper, strict = strict)
}

#' The convention is that the names of the parameters are always "x" and "path".
#' @family tree filter predicates
#' @param fun Function.
#' @return Logical(1).
is_predicate = function(fun) {
  stopifnot(is.function(fun))
  all(names(formals(fun)) == c("x", "path"))
}

#' Compose two or more predicate functions to make a combined predicate function.
#'
#' The combine function will probably be either `&&` or `||` to enforce the desired
#' `Logical(1)` return value.
#' @param funs List of predicate functions.
#' @param combine Function a function which is used to combine all the results into a single Logical.
#' @return Logical(1).
#' @export
path_compose = function(funs, combine = `&&`) {
  stopifnot(length(funs) > 1, all(vapply(funs, is_predicate, TRUE)))
  function(x, path) {
    status = TRUE
    for(fun in funs) {
      status <- combine(status, do.call(fun, list(x, path)))
      if(!status) {
        return(FALSE)
      }
    }
    status
  }
}

#' Test that all edges in the selected path exist below an upper bound.
#' @param x Graph.
#' @param path Index for graph giving the path the potential branch follows from root to leaf.
#' @param quantity Character(1) edge attribute name corresponding to numeric quantity.
#' @param lower Numeric(1).
#' @param upper Numeric(1).
#' @param strict Logical(1).
#' @return Logical(1).
#' @export
path_edges_all_above = function(quantity, lower = Inf, strict = TRUE) {
  path_edges_all_between(quantity, lower = lower, strict = strict)
}

#' Test that all nodes along the selected path have quantitative attributes which exist
#' within the desired bounds.
#' @param x Graph.
#' @param path Index for graph giving the path the potential branch follows from root to leaf.
#' @param quantity Character(1) edge attribute name corresponding to numeric quantity.
#' @param lower Numeric(1).
#' @param upper Numeric(1).
#' @param strict Logical(1).
#' @return Logical(1).
#' @export
path_nodes_all_between = function(quantity, lower = -Inf, upper = Inf, strict = TRUE) {
  function(x, path) {
    stopifnot(is_igraph(x), is_index(path), quantity %in% vertex_attr_names(x))
    y = vertex_attr(x, quantity)[path]
    if(strict) {
      all(y < upper & y > lower)
    } else {
      all(y <= upper & y >= lower)
    }
  }
}

#' Test that all edges in the selected path exist within the desired bounds.
#' @param x Graph.
#' @param path Index for graph giving the path the potential branch follows from root to leaf.
#' @param quantity Character(1) edge attribute name corresponding to numeric quantity.
#' @param lower Numeric(1).
#' @param upper Numeric(1).
#' @param strict Logical(1).
#' @param trans Function which transforms the resulting quantitative attribute.
#' @param test Function which summarizes the logical vector into a single logical value. Defaults to all,
#'   but could also be any or a more general check which says that most are.
#' @return Logical(1).
#' @importFrom igraph edge_attr_names is_igraph edge_attr
#' @export
path_nodes_between = function(quantity, lower = -Inf, upper = Inf, strict = TRUE, trans = identity, test = all) {
  function(x, path) {
    stopifnot(is_igraph(x), is_index(path), quantity %in% vertex_attr_names(x))
    y = vertex_attr(x, quantity)[path]
    y <- trans(y)
    if(strict) {
      test(y < upper & y > lower)
    } else {
      test(y <= upper & y >= lower)
    }
  }
}

#' Test that all nodes in the selected path exist below an upper bound.
#' @param x Graph.
#' @param path Index for graph giving the path the potential branch follows from root to leaf.
#' @param quantity Character(1) edge attribute name corresponding to numeric quantity.
#' @param lower Numeric(1).
#' @param upper Numeric(1).
#' @param strict Logical(1).
#' @return Logical(1).
#' @export
path_nodes_all_above = function(quantity, lower = Inf, strict = TRUE) {
  path_nodes_all_between(quantity, lower = lower, strict = strict)
}

#' Test that all nodes in the selected path exist below an upper bound.
#' @param x Graph.
#' @param path Index for graph giving the path the potential branch follows from root to leaf.
#' @param quantity Character(1) edge attribute name corresponding to numeric quantity.
#' @param lower Numeric(1).
#' @param upper Numeric(1).
#' @param strict Logical(1).
#' @return Logical(1).
#' @export
path_nodes_all_below = function(quantity, upper = Inf, strict = TRUE) {
  path_nodes_all_between(quantity, upper = upper, strict = strict)
}

#' Test that the nodes in a path end in a leaf which possesses some
#' quality.
#'
#' This can be used to prune a tree to just the nodes that
#' contribute to such a trunk along with the nodes which possess
#' the quality.
#'
#' This is useful for applications that need to computate an overall
#' fraction given a synthesis tree.
#' @param quality Character(1) quality name.
#' @param setting Vector(1).
#' @return Function -> Logical(1).
#' @importFrom igraph V is_igraph
#' @export
path_has_funny_leaf = function(quality, setting) {
  stopifnot(is_scalar(quality), is_scalar(setting))
  function(x, path) {
    stopifnot(is_igraph(x), is_index(path))
    z = vertex_attr(x, name = quality, index = V(x)[path])
    n = length(z)
    m = z[n]
    m == 1 && z[n] == setting
  }
}

#' Find connected parts within a tree.
#'
#' This is used to as a higher order function to help find connected monomers
#' when performing a tree union.
#' @param parts_in Function -> Logical.
#' @param components_in Function -> Logical.
#' @return Function x component -> Data Frame.
#' @importFrom igraph shortest_paths
#' @param importFrom tibble tibble
#' @export
find_connected_parts = function(parts_in, components_in) {
  function(x, component) {
    isect = intersect(component, components_in(x))
    spath = suppressWarnings(shortest_paths(x, from = isect, to = parts_in(x)))
    bind_rows(lapply(spath$vpath, function(p) {
      if(length(p) > 0) {
        tibble(from = names(p)[[1]], to = names(p)[2])
      } else {
        NULL
      }
    }))
  }
}

#' Add additional parts to the tree.
#'
#' This is used to implement a tree union for monomers. However,
#' there are additional possible applications.
#'
#' @inheritParams find_connected_parts
#' @importFrom igraph induced_subgraph union
#' @return Function.
#' @export
tree_parts_union = function(parts_in, components_in) {
  connected_parts = find_connected_parts(parts_in, components_in)
  function(x, y) {
    p1 = components_in(x)
    p2 = components_in(y)
    p = intersect(p1, p2)
    m1 = parts_in(y)
    cpart = connected_parts(y, p)$to
    m2 = unique(cpart)
    m = intersect(m1, m2)
    s = induced_subgraph(y, vids = c(p, m))
    igraph::union(x, s)
  }
}

#' Rename edge attributes
#' @param x Graph.
#' @param from Character(1) old edge name.
#' @param to Character(1) new edge name.
#' @param overwrite Logical(1).
#' @importFrom igraph edge_attr edge_attr_names delete_edge_attr set_edge_attr
#' @return Graph with renamed attributes.
#' @export
edge_attr_rename = function(x, from, to, overwrite = FALSE) {
  enames = edge_attr_names(x)
  stopifnot(from %in% enames,
            length(from) == 1, length(to) == 1)
  y = edge_attr(x, name = from)
  to_doesnt_exist = !to %in% enames
  stopifnot(to_doesnt_exist || overwrite)
  x <- delete_edge_attr(x, name = from)
  if(to_doesnt_exist) {
    set_edge_attr(x, name = to, value = y)
  } else {
    i = which(!is.na(y))
    set_edge_attr(x, name = to, index = i, value = y[i])
  }
}

#' Find names in graph which failed to merge properly during a tree union.
#' @param original Character.
#' @param after Character.
#' @importFrom stringr str_detect
#' @importFrom dplyr filter
names_which_failed_to_merge = function(original, after) {
  pos = as.data.frame(expand.grid(original = original, after = after, stringsAsFactors = FALSE))
  found = filter(pos, str_detect(after, pattern = paste0("^", original, "_[0-9]+$")))
  unique(found$after)
}

#' Merge edge attributes.
#'
#' @param x Graph.
#' @param new_names Character names to merge in case that can suffixed with numbers.
#' @return Graph.
merge_edge_attributes = function(x, new_names) {
  old_names = sub(pattern = "_[0-9]+$", replacement = "", x = new_names)
  idx = seq_along(new_names)
  for(i in idx) {
    x <- edge_attr_rename(x, from = new_names[[i]], to = old_names[[i]], overwrite = TRUE)
  }
  x
}

#' Hasty tree union provides a hack to deal with the strange union behavior of igraph.
#'
#' igraph seems to work with node attributes just fine, but it seems to barf on edge attributes.
#'
#' This tool enables clean merging of both edges and nodes.
#'
#' This function could very well be generalized. However, that was not needed for the
#' immediate applications.
#' @param tree_union Function(Graph, Graph) -> Graph
#' @return Function which when given two graphs, finds their union.
#' @export
hasty_tree_union = function(tree_union) {
  function(x, y) {
    a1 = edge_attr_names(x)
    a2 = edge_attr_names(y)
    z = tree_union(x, y)
    a3 = edge_attr_names(z)
    nm = names_which_failed_to_merge(c(a1, a2), a3)
    merge_edge_attributes(z, nm)
  }
}

#' Test if name is in the nodes of tree.
#'
#' For more specific queries, the tree will need to be filtered first.
#' @param x IGraph tree.
#' @param name Character name of node.
#' @return Logical.
#' @importFrom igraph V
#' @export
tree_has = function(x, name) {
  name %in% V(x)$name
}

#' Produce a summary table describing propagation of a quantity from the
#' root to each non-root node.
#' @param x Graph.
#' @param quantity Character(1) name for a quantitative attribute of the graph.
#' @importFrom igraph all_simple_paths edge_attr edge_attr_names
#' @importFrom tibble tibble
#' @return Data Frame
#' @export
edge_path_summary = function(x, quantity) {
  stopifnot(quantity %in% edge_attr_names(x))
  r = tree_root(x)
  b = tree_branch(x)
  l = tree_leaf(x)
  path = all_simple_paths(x, from = r, to = c(b, l), mode = "out")
  dest = vapply(path, function(p) tree_path_leaf(p), "A")
  psrl = vapply(path, function(p) paste(names(p), collapse = "->"), "A")
  mult = vapply(path, function(p) {
    y = edge_attr(x, name = quantity, index = E(x, path = p))
    if(is.null(y)) {
      return(0)
    }
    prod(y)
  }, 1)
  tibble(path = psrl, destination = dest, weight = mult)
}

#' Helper function to plot a tree horizontally.
#' @param Graph tree object.
#' @return Matrix.
#' @importFrom igraph layout_as_tree
#' @export
horizontal_tree_layout = function(x) {
  lyt = layout_as_tree(x)
  -lyt[,2:1]
}

#' Compute the aggregation totals so that they can be added as attributes
#' to the graph.
#'
#' @param x Graph tree object.
#' @param part Character(1) name of edge attribute holding partitions.
#' @return Data Frame
#' @importFrom igraph vertex_attr_names all_simple_paths edge_attr_names
#' @importFrom dplyr group_by summarize rename add_row
#' @importFrom tibble add_row
#' @export
aggregate_totals = function(x, part = "fraction") {
  stopifnot("Only one attribute name for partitions expected." = is_scalar(part),
            "Rooted trees have not yet been decorated with partitions" = part %in% edge_attr_names(x))
  smry = edge_path_summary(x, part)
  dest = group_by(smry, destination)
  totl <- summarize(dest, total = sum(weight))
  totl <- rename(totl, reference = destination)
  # The root node has a total of 1 by definition.
  root = tree_root(x)
  add_row(totl, reference = names(root), total = 1, .before = 1)
}

#' Test that a graph object is a rooted tree.
#' @param x Graph(1).
#' @return Logical(1).
#' @export
is_rooted_tree = function(x) {
  is.igraph(x) && is_treelike(x)
}

#' Compute the partitioning for a tree.
#' @param x IGraph rooted tree.
#' @param part Character(1) name of partition edge attribute.
#' @param quality Character(1) name of categorical node attribute.
#' @param setting Character levels of QUALITY which are relevant.
#' @return Data Frame.
#' @examples
#' \dontrun{
#' test = import_tree("{A{B{F{G}{H}}{J}}{C{D}{E}}}")
#' testd =
#'   test %>%
#'     decorate_tree(tree_census(test) %>%
#'                   mutate(role = recode(reference,
#'                                        "A" = "S", "B" = "I", "C" = "I", D = "F",
#'                                        E = "P", F = "F", J = "C", G = "C", H = "C"))) %>%
#'     decorate_tree(tree_family(test) %>%
#'                     mutate(x = paste0(parent, child),
#'                            weight = recode(x,
#'                                            "AB" = 0.3, "AC" = 0.7, "CD" = 0.2,
#'                                            "CE" = 0.8, "BF" = 0.3, "BJ" = 0.7,
#'                                            FG = 0.9, FH = 0.1)))
#' # and actually running the example
#' testd %>%
#'   distinct_partition(part = "weight", quality = "role", setting = c("F", "C", "P"))
#' }
#' @importFrom dplyr mutate
#' @importFrom igraph delete_vertex_attr vertex_attr_names vcount
#' @importFrom magrittr %>%
#' @importFrom rlang sym
#' @export
distinct_partition = function(x, part, quality, setting) {
  stopifnot(length(part) == 1, length(quality) == 1)
  stopifnot(quality %in% vertex_attr_names(x),
            part %in% edge_attr_names(x))
  # not all settings could be in the current tree
  found_settings = unique(vertex_attr(x, quality))
  missing_settings <- setting[! setting %in% found_settings]

  x <- set_vertex_attr(x, name = quality, index = tree_root(x), value = "root_")
  # otherwise, filter the tree and iterate through settings
  dec = tree_node_decorations(x) %>%
    mutate(interest_ = !!sym(quality) %in% setting)
  fx = x %>%
    decorate_tree(dec) %>%
    tree_filter(path_has_distinct_leaf("interest_", TRUE))
  if(vcount(fx) == 0) {
    warning("No vertices after filtering to interesting settings!")
    return(NA_real_)
  }
  fx <- fx %>%
    delete_vertex_attr(name = "interest_")
  vapply(setting, function(s) {
    if(s %in% missing_settings) {
      return(setNames(0, s))
    }

    sx = fx %>%
      tree_filter(path_has_distinct_leaf(quality, s))
    if(vcount(sx) == 0) {
      # warning("No vertices after filtering to a particular quality: ", s)
      return(setNames(0, s))
    }
    sx %>%
      tree_root_aggregation(part) %>%
      sum() %>%
      setNames(s)
  }, 0.1, USE.NAMES = TRUE)
}

#' Prune a tree by inspecting the qualitative attributes of a node.
#'
#' This function needs to ensure that each leaf of the tree ends with the first
#' instance of QUALITY with SETTING.
#' @param x Graph.
#' @param quality Character(1).
#' @param setting Character(1).
#' @return Graph.
#' @importFrom igraph E vertex_attr delete_edges
#' @export
tree_prune = function(x, quality, setting) {
  stopifnot(length(quality) == 1)
  stopifnot(quality %in% vertex_attr_names(x))
  # not all settings could be in the current tree
  found_settings = unique(vertex_attr(x, quality))
  missing_settings <- setting[! setting %in% found_settings]

  #x <- set_vertex_attr(x, name = quality, index = tree_root(x), value = "root_")
  # otherwise, filter the tree and iterate through settings
  dec = tree_node_decorations(x) %>%
    mutate(interest_ = !!sym(quality) %in% setting)
  fx = x %>%
    decorate_tree(dec) %>%
    tree_filter(path_has_distinct_leaf("interest_", TRUE))
  if(vcount(fx) == 0) {
    warning("No vertices after filtering to interesting settings!")
    return(make_empty_graph())
  }
  fx <- fx %>%
    delete_vertex_attr(name = "interest_")
  # TODO:
  # Document how this edge query works or atleast what it's trying to do
  fx %>%
    delete_edges(E(fx)[from(vertex_attr(fx, quality) %in% setting)])
}


missing_required_levels = function(tree, attribute, setting) {
  !any(setting %in% vertex_attr(tree, attribute))
}

#' Tree filter function with paths.
#' @param test Function which returns a scalar logical.
#' @param quality Character(1) node attribute.
#' @return Function.
#' @export
path_ends_uniquely_satisfy = function(test, quality = "name") {
  function(x, path) {
    stopifnot(is_igraph(x), is_index(path))
    z = vertex_attr(x, name = quality, index = V(x)[path])
    n = length(z)
    res = test(z)
    m = sum(res)
    m == 1 && res[n]
  }
}

#' Enumerate which nodes are reachable from a source node.
#' @param x Graph.
#' @param from Vertex.
#' @param loop Function iteration.
#' @param ... extra arguments to loop.
#' @return Vertex.
#' @export
connected_to = function(x, from, loop = lapply, ...) {
  out = loop(from, function(z) {
    spath = suppressWarnings(shortest_paths(x, z))
    ys = Filter(function(x) length(x) > 1, spath$vpath)
    y  = unique(unlist(lapply(ys, names)))
    y[! y %in% from]
  }, ...)
  unique(unlist(out))
}

#' Simple filter around the vertex attribute names which excludes the reserved
#' attribute: name.
#' @param x Graph.
#' @return Character.
vertex_attr_names_except_name = function(x) {
  nm = vertex_attr_names(x)
  nm[nm != "name"]
}

#' Augment a rooted tree object
#'
#' Augment tree with data from another tree or forest of trees.
#' @param x Graph tree to augment.
#' @param y Graph data to augment tree with.
#' @return Graph augmented tree.
#' @importFrom igraph V induced_subgraph union is_igraph gorder edge_attr_names
#' @export
augment_tree = function(x, y) {
  # TODO:
  # Consider the case where no possible augmentation can be done. What then?
  # Is returning the original object really the right idea?
  stopifnot("The supplied object is not a graph." = is_igraph(x),
            "The supplied object is an empty graph." = !is_empty_graph(x),
            "The supplied object is not a tree." = is_treelike(x),
            "The supplied augmentation object is not a graph." = is_igraph(y))

  nm = names(V(x))
  am = names(V(y))
  p  = intersect(nm, am)
  m  = connected_to(y, from = p)
  z  = induced_subgraph(y, vids = c(m, p))
  u  = igraph::union(x, z)
  ex = edge_attr_names(x)
  ey = edge_attr_names(y)
  eu = edge_attr_names(u)
  fe = names_which_failed_to_merge(c(ex, ey), eu)
  me = merge_edge_attributes(u, fe)
  vx = vertex_attr_names_except_name(x)
  vy = vertex_attr_names_except_name(y)
  vu = vertex_attr_names_except_name(me)
  fv = names_which_failed_to_merge(c(vx, vy), vu)
  merge_node_attributes(me, fv)
}

#' Rename vertex attribute.
#' @param x Graph.
#' @param from Character(1).
#' @param to Character(1).
#' @param overwrite Logical(1).
#' @return Graph.
#' @export
vertex_attr_rename = function(x, from, to, overwrite = FALSE) {
  vnames = vertex_attr_names_except_name(x)
  stopifnot(from %in% vnames, length(from) == 1, length(to) ==
              1)
  y = vertex_attr(x, name = from)
  to_doesnt_exist = !to %in% vnames
  stopifnot(to_doesnt_exist || overwrite)
  x <- delete_vertex_attr(x, name = from)
  if (to_doesnt_exist) {
    set_vertex_attr(x, name = to, value = y)
  }
  else {
    i = which(!is.na(y))
    set_vertex_attr(x, name = to, index = i, value = y[i])
  }
}

#' Merge identical node attributes after a union.
#' @param x Graph.
#' @param new_names Character.
#' @return Graph.
merge_node_attributes = function(x, new_names) {
  old_names = sub(pattern = "_[0-9]+$", replacement = "", x = new_names)
  idx = seq_along(new_names)
  for(i in idx) {
    x <- vertex_attr_rename(x, from = new_names[[i]], to = old_names[[i]], overwrite = TRUE)
  }
  x
}

missing_node_attribute = function(x, name) {
  all(vertex_attr_names(x) != name)
}

missing_edge_attribute = function(x, name) {
  all(edge_attr_names(x) != name)
}

#' Show child nodes under root
#'
#' Show which vertices are descendants of the specified root or branch or leaf (none in which case).
#' @param x Tree which is an igraph object.
#' @param root Vertex of igraph object. Defaults to the root. However,
#'   this is not necessary. It could start from any node in the network.
#' @return Vector of IGraph vertices
#' @importFrom igraph dfs
#' @export
tree_descendants = function(x, root = tree_root(x)) {
  # TODO:
  # The documentation didn't really make much sense to me
  children = neighbors(x, root, mode = "out")
  no_descendants = length(children) == 0
  if(no_descendants) {
    # leaf nodes have no descendants so return empty vertex vector
    return(V(x)[0])
  }
  # Perform a search to find all descendants
  s = dfs(x, root, mode = "out", unreachable = FALSE)
  y = na.omit(s$order)
  n = length(y)
  y[2:n] # NOTE: these vertex objects have no negative indexing support

}

#' Summarize relative importance of tree branches
#'
#' Produce a distribution of summary values for each branch in the tree (excluding the root).
#'
#' The goal is to help identify which branches are most important for the tree.
#'
#' This data would be very useful when a part of a data frame containing also the depth of the
#' node as well as the fraction of stuff entering at that node.
#' @param x Tree.
#' @param v Vector indexing or referencing vertices which are deemed as branches.
#' @param fun Function -> Numeric(1). Defaults to \code{length}.
#' @return Numeric vector.
#' @export
tree_descendant_distribution = function(x, v = V(x), fun = length) {
  stopifnot(is_treelike(x))
  d = vapply(v, function(b) fun(tree_descendants(x, root = b)), 1)
  sort(d, decreasing = TRUE)
}

#' Normalize the array relative to the fraction of the largest value.
#' @param x Numeric(k).
#' @param check_nonnegative Logical(1). Defaults to TRUE.
#' @param check_first_is_max Logical(1). Defaults to TRUE.
#' @return Numeric(k-1).
fraction_of_first = function(x, check_nonnegative = TRUE, check_first_is_max = TRUE) {
  if(check_nonnegative) {
    stopifnot(all(x >= 0 & !is.na(x)))
  }
  i = which.max(x)
  if(check_first_is_max) {
    stopifnot(i[1] == 1)
  }
  x[-1]/x[i]
}

#' Visualize the tree descendant data using a simple barplot.
#'
#' This plot shows which branch descendants of root have the most parts.
#' @param x Numeric output from \code{tree_descendant_distribution} applied to a graph.
#' @param y Numeric processing of raw distribution data. Defaults to normalizing and reversing.
#' @param show_top Numeric(1) number of nodes to show.
#' @param limits Numeric(2) limits of plot to show.
#' @return Nothing.
#' @export
tree_descendant_barplot = function(x, y = rev(fraction_of_first(x)),
                                   show_top = min(length(y), 50),
                                   limits = c(min(y, 0), max(y, 1))) {
  z = y[seq_along(show_top)]
  stopifnot(length(z) > 0)
  barplot(z, horiz = TRUE, xlim = limits)
}

#' Combine many rooted trees together to form a forest
#' @param ... Extra
#' @return Igraph object
#' @export
tree_combine = function(...) {
  xs = list(...)
  do.call(igraph::union, xs)
}
