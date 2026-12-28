## Test environments

* Windows 11, R 4.6.2

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Notes

* The maps are made with free map services. When a service does not answer, the package
  stops or warns with an informative message. The examples and the tests work without internet.
* Files are written only in the temporary folder. The interactive application keeps the
  downloaded map data in `tools::R_user_dir("maypi", "cache")`.
