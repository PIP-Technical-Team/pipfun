# Get info of a branch in a GitHub repo

Get info of a branch in a GitHub repo

## Usage

``` r
get_branch_info_from_gh(
  owner = getOption("pipfun.ghowner"),
  repo,
  branch = "main",
  gh_func = gh::gh,
  creds_func = get_github_creds,
  url_func = info_from_url
)
```

## Arguments

- owner:

  character: owner of repo

- repo:

  character: repository name

- branch:

  character: branch name (default is "main")

- gh_func:

  function: function used to call the GitHub API (default is
  [`gh::gh`](https://gh.r-lib.org/reference/gh.html))

- creds_func:

  function: function used to retrieve GitHub credentials (default is
  `get_github_creds`)

- url_func:

  function: function used to extract additional information from the
  protection URL (default is `info_from_url`)

## Value

Complete response from GET method of GitHub API

## Examples

``` r
get_branch_info_from_gh(owner     = getOption("pipfun.ghowner"),
                        repo      = "pip_info",
                        branch    = "releases")
#> Git credentials are missing or invalid in non-interactive mode.
#> Waiting 377s for retry backoff ■                               
#> Waiting 377s for retry backoff ■                               
#> Waiting 377s for retry backoff ■                               
#> Waiting 377s for retry backoff ■■                              
#> Waiting 377s for retry backoff ■■                              
#> Waiting 377s for retry backoff ■■                              
#> Waiting 377s for retry backoff ■■                              
#> Waiting 377s for retry backoff ■■■                             
#> Waiting 377s for retry backoff ■■■                             
#> Waiting 377s for retry backoff ■■■                             
#> Waiting 377s for retry backoff ■■■                             
#> Waiting 377s for retry backoff ■■■■                            
#> Waiting 377s for retry backoff ■■■■                            
#> Waiting 377s for retry backoff ■■■■                            
#> Waiting 377s for retry backoff ■■■■                            
#> Waiting 377s for retry backoff ■■■■■                           
#> Waiting 377s for retry backoff ■■■■■                           
#> Waiting 377s for retry backoff ■■■■■                           
#> Waiting 377s for retry backoff ■■■■■                           
#> Waiting 377s for retry backoff ■■■■■■                          
#> Waiting 377s for retry backoff ■■■■■■                          
#> Waiting 377s for retry backoff ■■■■■■                          
#> Waiting 377s for retry backoff ■■■■■■                          
#> Waiting 377s for retry backoff ■■■■■■                          
#> Waiting 377s for retry backoff ■■■■■■■                         
#> Waiting 377s for retry backoff ■■■■■■■                         
#> Waiting 377s for retry backoff ■■■■■■■                         
#> Waiting 377s for retry backoff ■■■■■■■                         
#> Waiting 377s for retry backoff ■■■■■■■■                        
#> Waiting 377s for retry backoff ■■■■■■■■                        
#> Waiting 377s for retry backoff ■■■■■■■■                        
#> Waiting 377s for retry backoff ■■■■■■■■                        
#> Waiting 377s for retry backoff ■■■■■■■■■                       
#> Waiting 377s for retry backoff ■■■■■■■■■                       
#> Waiting 377s for retry backoff ■■■■■■■■■                       
#> Waiting 377s for retry backoff ■■■■■■■■■                       
#> Waiting 377s for retry backoff ■■■■■■■■■■                      
#> Waiting 377s for retry backoff ■■■■■■■■■■                      
#> Waiting 377s for retry backoff ■■■■■■■■■■                      
#> Waiting 377s for retry backoff ■■■■■■■■■■                      
#> Waiting 377s for retry backoff ■■■■■■■■■■■                     
#> Waiting 377s for retry backoff ■■■■■■■■■■■                     
#> Waiting 377s for retry backoff ■■■■■■■■■■■                     
#> Waiting 377s for retry backoff ■■■■■■■■■■■                     
#> Waiting 377s for retry backoff ■■■■■■■■■■■■                    
#> Waiting 377s for retry backoff ■■■■■■■■■■■■                    
#> Waiting 377s for retry backoff ■■■■■■■■■■■■                    
#> Waiting 377s for retry backoff ■■■■■■■■■■■■                    
#> Waiting 377s for retry backoff ■■■■■■■■■■■■                    
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■                   
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■                   
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■                   
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■                   
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■                  
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■                  
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■                  
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■                  
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■                 
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■                 
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■                 
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■                 
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■                
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■                
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■                
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■                
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■               
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■               
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■               
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■               
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■               
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■              
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■              
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■              
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■              
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■             
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■             
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■             
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■             
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■            
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■            
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■            
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■            
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■           
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■           
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■           
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■           
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■          
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■          
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■          
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■          
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■         
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■         
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■         
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■         
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■         
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■        
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■        
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■        
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■        
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■       
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■       
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■       
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■       
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■      
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■      
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■      
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■      
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■     
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■     
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■     
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■     
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■    
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■    
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■    
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■    
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■    
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■   
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■   
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■   
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■   
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■  
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■ 
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■ 
#> Waiting 377s for retry backoff ■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■■ 
#> Error in gh_func("GET /repos/{owner}/{repo}/branches/{branch}", owner = owner,     repo = repo, branch = branch, .token = creds$password): GitHub API error (403): API rate limit exceeded for 3.42.157.110. (But
#> here's the good news: Authenticated requests get a higher rate limit. Check out
#> the documentation for more details.)
#> ℹ Read more at
#>   <https://docs.github.com/rest/overview/resources-in-the-rest-api#rate-limiting>
```
