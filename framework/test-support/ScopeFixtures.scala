package app

import marcel.policy.{MarcelScope, ScopeRegistry}

import Copy.given

object ScopeFixtures:
  enum FixtureScope extends MarcelScope derives ScopeRegistry:
    case ManageBookings, Reviewer

  enum AppRole extends MarcelScope derives ScopeRegistry:
    case Owner, Lead, Member

  enum OwnerAndMember extends MarcelScope derives ScopeRegistry:
    case Owner, Member

  enum ThingsScope extends MarcelScope derives ScopeRegistry:
    case `things:manage`

  enum OrganizerScope extends MarcelScope derives ScopeRegistry:
    case Organizador

  enum BuilderScope extends MarcelScope derives ScopeRegistry:
    case builder

  enum ViewOnly extends MarcelScope derives ScopeRegistry:
    case `projects:view`

  enum TestScope extends MarcelScope derives ScopeRegistry:
    case ViewProjects, ManageProjects

  enum AppScope extends MarcelScope derives ScopeRegistry:
    case ManageMembers, Accountant, Auditor

  enum OnlyManageMembers extends MarcelScope derives ScopeRegistry:
    case ManageMembers

  enum CollidingScope extends MarcelScope derives ScopeRegistry:
    case marcelPower

  enum AdminScope extends MarcelScope derives ScopeRegistry:
    case `members:manage`
