/** Types generated for queries found in "lib/auth.sql" */
import { PreparedQuery } from '@pgtyped/runtime';

export type Json = null | boolean | number | string | Json[] | { [key: string]: Json };

export type NumberOrString = number | string;

export type stringArray = (string)[];

/** 'HandoffEvent' parameters type */
export interface IHandoffEventParams {
  eventId: NumberOrString;
}

/** 'HandoffEvent' return type */
export interface IHandoffEventResult {
  tenant_id: string;
}

/** 'HandoffEvent' query type */
export interface IHandoffEventQuery {
  params: IHandoffEventParams;
  result: IHandoffEventResult;
}

const handoffEventIR: any = {"usedParamSet":{"eventId":true},"params":[{"name":"eventId","required":true,"transform":{"type":"scalar"},"locs":[{"a":39,"b":47}]}],"statement":"select tenant_id from event where id = :eventId! and is_public"};

/**
 * Query generated from SQL:
 * ```
 * select tenant_id from event where id = :eventId! and is_public
 * ```
 */
export const handoffEvent = new PreparedQuery<IHandoffEventParams,IHandoffEventResult>(handoffEventIR);


/** 'CreateHandoffOtp' parameters type */
export interface ICreateHandoffOtpParams {
  eventId?: NumberOrString | null | void;
  intent: string;
  tenantId: NumberOrString;
  userId: NumberOrString;
}

/** 'CreateHandoffOtp' return type */
export interface ICreateHandoffOtpResult {
  access_token: string;
}

/** 'CreateHandoffOtp' query type */
export interface ICreateHandoffOtpQuery {
  params: ICreateHandoffOtpParams;
  result: ICreateHandoffOtpResult;
}

const createHandoffOtpIR: any = {"usedParamSet":{"userId":true,"tenantId":true,"intent":true,"eventId":true},"params":[{"name":"userId","required":true,"transform":{"type":"scalar"},"locs":[{"a":81,"b":88}]},{"name":"tenantId","required":true,"transform":{"type":"scalar"},"locs":[{"a":91,"b":100}]},{"name":"intent","required":true,"transform":{"type":"scalar"},"locs":[{"a":103,"b":110}]},{"name":"eventId","required":false,"transform":{"type":"scalar"},"locs":[{"a":113,"b":120}]}],"statement":"insert into otp_token (user_id, tenant_id, intent, event_id, expires_at)\nvalues (:userId!, :tenantId!, :intent!, :eventId, now() + interval '10 minutes')\nreturning access_token"};

/**
 * Query generated from SQL:
 * ```
 * insert into otp_token (user_id, tenant_id, intent, event_id, expires_at)
 * values (:userId!, :tenantId!, :intent!, :eventId, now() + interval '10 minutes')
 * returning access_token
 * ```
 */
export const createHandoffOtp = new PreparedQuery<ICreateHandoffOtpParams,ICreateHandoffOtpResult>(createHandoffOtpIR);


/** 'OtpDestination' parameters type */
export interface IOtpDestinationParams {
  token: string;
}

/** 'OtpDestination' return type */
export interface IOtpDestinationResult {
  event_id: string | null;
  intent: string;
  tenant_id: string;
}

/** 'OtpDestination' query type */
export interface IOtpDestinationQuery {
  params: IOtpDestinationParams;
  result: IOtpDestinationResult;
}

const otpDestinationIR: any = {"usedParamSet":{"token":true},"params":[{"name":"token","required":true,"transform":{"type":"scalar"},"locs":[{"a":71,"b":77}]}],"statement":"select intent, event_id, tenant_id from otp_token where access_token = :token!"};

/**
 * Query generated from SQL:
 * ```
 * select intent, event_id, tenant_id from otp_token where access_token = :token!
 * ```
 */
export const otpDestination = new PreparedQuery<IOtpDestinationParams,IOtpDestinationResult>(otpDestinationIR);


/** 'Tenants' parameters type */
export type ITenantsParams = void;

/** 'Tenants' return type */
export interface ITenantsResult {
  accent_dark: stringArray | null;
  accent_light: stringArray | null;
  address: Json | null;
  bank_account: string;
  /** @behavior -attribute:insert -attribute:update */
  created_at: Date | null;
  csts_id: number | null;
  cz_dic: string;
  cz_ico: string;
  description: string;
  enableRegistration: boolean;
  features: stringArray;
  id: string;
  lockEventsByDefault: boolean;
  name: string;
  origins: stringArray;
  useTrainerInitials: boolean;
}

/** 'Tenants' query type */
export interface ITenantsQuery {
  params: ITenantsParams;
  result: ITenantsResult;
}

const tenantsIR: any = {"usedParamSet":{},"params":[],"statement":"select id, name, origins, cz_ico, cz_dic, to_json(address) as address,\n  description, bank_account, csts_id, created_at, accent_light, accent_dark, features::text[] as \"features!\",\n  enable_registration as \"enableRegistration\", lock_events_by_default as \"lockEventsByDefault\",\n  use_trainer_initials as \"useTrainerInitials\"\nfrom public.tenant order by id"};

/**
 * Query generated from SQL:
 * ```
 * select id, name, origins, cz_ico, cz_dic, to_json(address) as address,
 *   description, bank_account, csts_id, created_at, accent_light, accent_dark, features::text[] as "features!",
 *   enable_registration as "enableRegistration", lock_events_by_default as "lockEventsByDefault",
 *   use_trainer_initials as "useTrainerInitials"
 * from public.tenant order by id
 * ```
 */
export const tenants = new PreparedQuery<ITenantsParams,ITenantsResult>(tenantsIR);


