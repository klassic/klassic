Add-Type -AssemblyName UIAutomationClient, UIAutomationTypes
$p = Start-Process $args[0] -PassThru
Start-Sleep 4
$walker = [System.Windows.Automation.TreeWalker]::ControlViewWalker
function Show($e, $depth) {
  if ($depth -gt 8) { return }
  $c = $e.Current
  $value = ''
  try { $value = $e.GetCurrentPattern([System.Windows.Automation.ValuePattern]::Pattern).Current.Value } catch { }
  "$('  ' * $depth)$($c.ControlType.ProgrammaticName -replace 'ControlType.','') '$($c.Name)' help='$($c.HelpText)' value='$value' labeled='$($c.LabeledBy.Current.Name)'"
  $k = $walker.GetFirstChild($e); $n = 0
  while ($k -ne $null -and $n -lt 30) { Show $k ($depth + 1); $k = $walker.GetNextSibling($k); $n++ }
}
$p.Refresh()
$cond = New-Object System.Windows.Automation.PropertyCondition ([System.Windows.Automation.AutomationElement]::ProcessIdProperty, $p.Id)
foreach ($w in [System.Windows.Automation.AutomationElement]::RootElement.FindAll('Children', $cond)) { Show $w 0 }
Stop-Process -Id $p.Id
