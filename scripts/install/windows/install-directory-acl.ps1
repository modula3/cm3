param(
    [Parameter(Mandatory = $true)]
    [ValidateSet('Protect', 'Verify')]
    [string] $Action,
    [Parameter(Mandatory = $true)]
    [string] $Directory
)

$ErrorActionPreference = 'Stop'

$administrators = [System.Security.Principal.SecurityIdentifier]::new('S-1-5-32-544')
$system = [System.Security.Principal.SecurityIdentifier]::new('S-1-5-18')
$users = [System.Security.Principal.SecurityIdentifier]::new('S-1-5-32-545')
$inheritance = [System.Security.AccessControl.InheritanceFlags]'ContainerInherit, ObjectInherit'
$propagation = [System.Security.AccessControl.PropagationFlags]::None
$allow = [System.Security.AccessControl.AccessControlType]::Allow
$trustedInstaller = 'S-1-5-80-956008885-3418522649-1831038044-1853292631-2271478464'

function Assert-TrustedParents {
    param([string] $Path)

    # A writable parent can replace a protected child through its own access rule.
    $parent = [System.IO.Directory]::GetParent([System.IO.Path]::GetFullPath($Path))
    $dangerousRights = [int]([System.Security.AccessControl.FileSystemRights]::DeleteSubdirectoriesAndFiles) -bor
        [int]([System.Security.AccessControl.FileSystemRights]::ChangePermissions) -bor
        [int]([System.Security.AccessControl.FileSystemRights]::TakeOwnership) -bor
        268435456

    while ($parent) {
        $item = Get-Item -LiteralPath $parent.FullName -Force
        if ($item.Attributes -band [System.IO.FileAttributes]::ReparsePoint) {
            throw "The CM3 parent directory must not be a reparse point: $parent"
        }

        $acl = Get-Acl -LiteralPath $parent.FullName
        $owner = $acl.GetOwner([System.Security.Principal.SecurityIdentifier]).Value
        if ($owner -notin @($administrators.Value, $system.Value, $trustedInstaller)) {
            throw "The CM3 parent directory has an untrusted owner: $parent"
        }

        foreach ($rule in $acl.GetAccessRules($true, $true,
            [System.Security.Principal.SecurityIdentifier])) {
            if ($rule.AccessControlType -ne $allow -or
                $rule.IdentityReference.Value -in @($administrators.Value, $system.Value, $trustedInstaller) -or
                ($rule.PropagationFlags -band
                    [System.Security.AccessControl.PropagationFlags]::InheritOnly)) {
                continue
            }
            $replaceRights = $dangerousRights
            if ($parent.Parent) {
                $replaceRights = $replaceRights -bor
                    [int]([System.Security.AccessControl.FileSystemRights]::Delete)
            }
            if (([int]$rule.FileSystemRights -band $replaceRights) -ne 0) {
                throw "A standard account can replace the CM3 parent directory: $parent"
            }
        }
        $parent = $parent.Parent
    }
}

function New-ProtectedAcl {
    $acl = [System.Security.AccessControl.DirectorySecurity]::new()
    $acl.SetOwner($administrators)
    $acl.SetAccessRuleProtection($true, $false)

    foreach ($entry in @(
        @($administrators, [System.Security.AccessControl.FileSystemRights]::FullControl),
        @($system, [System.Security.AccessControl.FileSystemRights]::FullControl),
        @($users, [System.Security.AccessControl.FileSystemRights]::ReadAndExecute)
    )) {
        $rule = [System.Security.AccessControl.FileSystemAccessRule]::new(
            $entry[0], $entry[1], $inheritance, $propagation, $allow
        )
        $acl.AddAccessRule($rule)
    }
    return $acl
}

function Assert-ProtectedAcl {
    param([string] $Path)

    $item = Get-Item -LiteralPath $Path -Force
    if (-not $item.PSIsContainer -or
        ($item.Attributes -band [System.IO.FileAttributes]::ReparsePoint)) {
        throw "The CM3 directory must be a regular directory: $Path"
    }

    $actual = Get-Acl -LiteralPath $Path
    $expected = New-ProtectedAcl
    if (-not $actual.AreAccessRulesProtected -or
        $actual.GetOwner([System.Security.Principal.SecurityIdentifier]).Value -ne $administrators.Value) {
        throw "The CM3 directory has an unsafe owner or inherited permissions: $Path"
    }

    $actualRules = @($actual.GetAccessRules($true, $true, [System.Security.Principal.SecurityIdentifier]))
    $expectedRules = @($expected.GetAccessRules($true, $true, [System.Security.Principal.SecurityIdentifier]))
    if ($actualRules.Count -ne $expectedRules.Count) {
        throw "The CM3 directory has unexpected access rules: $Path"
    }

    foreach ($expectedRule in $expectedRules) {
        $matchingRules = @($actualRules | Where-Object {
            $_.IdentityReference.Value -eq $expectedRule.IdentityReference.Value -and
            $_.AccessControlType -eq $expectedRule.AccessControlType -and
            $_.FileSystemRights -eq $expectedRule.FileSystemRights -and
            $_.InheritanceFlags -eq $expectedRule.InheritanceFlags -and
            $_.PropagationFlags -eq $expectedRule.PropagationFlags -and
            -not $_.IsInherited
        })
        if ($matchingRules.Count -ne 1) {
            throw "The CM3 directory has unexpected access rules: $Path"
        }
    }
}

Assert-TrustedParents -Path $Directory

if ($Action -eq 'Protect') {
    $protectedAcl = New-ProtectedAcl
    if (-not (Test-Path -LiteralPath $Directory)) {
        # Creation applies the ACL before another account can access the new folder.
        [System.IO.Directory]::CreateDirectory($Directory, $protectedAcl) | Out-Null
    } else {
        $item = Get-Item -LiteralPath $Directory -Force
        if (-not $item.PSIsContainer -or
            ($item.Attributes -band [System.IO.FileAttributes]::ReparsePoint)) {
            throw "The CM3 directory must be a regular directory: $Directory"
        }
        Set-Acl -LiteralPath $Directory -AclObject $protectedAcl
    }
}

Assert-TrustedParents -Path $Directory
Assert-ProtectedAcl -Path $Directory
